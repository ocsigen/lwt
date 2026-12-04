(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* The bounded channel: nothing is lost or duplicated, the bound is respected,
   canceling either side loses nothing, and a consumer sees the end.

   Needs a second domain, hence OCaml 5. *)

open Lwt.Infix

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

let () =
  (* One producer here, one consumer on another domain, more items than the
     capacity so that the producer really does wait. *)
  let s : int Lwt_multicore.Channel.t =
    Lwt_multicore.Channel.create ~capacity:2
  in
  let n = 50 in
  let sum = Atomic.make 0 in
  let taken = Atomic.make 0 in
  let consumer =
    Domain.spawn (fun () ->
      let rec loop () =
        Lwt_multicore.Channel.take s >>= function
        | None -> Lwt.return_unit
        | Some v ->
            ignore (Atomic.fetch_and_add sum v);
            Atomic.incr taken;
            loop ()
      in
      Lwt_main.run (loop ()))
  in
  Lwt_main.run
    (let rec produce i =
       if i > n
       then Lwt.return_unit
       else Lwt_multicore.Channel.push s i >>= fun () -> produce (i + 1)
     in
     produce 1);
  Lwt_multicore.Channel.close s;
  Domain.join consumer;
  check "every item arrived exactly once"
    (Atomic.get taken = n && Atomic.get sum = n * (n + 1) / 2);
  (* The bound is real: with nobody taking, a third push must wait. *)
  let b : int Lwt_multicore.Channel.t =
    Lwt_multicore.Channel.create ~capacity:2
  in
  check "two fit"
    (Lwt.state (Lwt_multicore.Channel.push b 1) = Lwt.Return ()
    && Lwt.state (Lwt_multicore.Channel.push b 2) = Lwt.Return ());
  let blocked = Lwt_multicore.Channel.push b 3 in
  check "and the third waits" (Lwt.state blocked = Lwt.Sleep);
  check "the channel holds its capacity" (Lwt_multicore.Channel.length b = 2);
  (* Taking one lets the blocked producer through. *)
  check "taking frees a slot"
    (Lwt_main.run (Lwt_multicore.Channel.take b) = Some 1);
  check "and the waiting push goes through"
    (Lwt_main.run (blocked >>= fun () -> Lwt.return_true));
  check "order is preserved"
    (Lwt_main.run (Lwt_multicore.Channel.take b) = Some 2
    && Lwt_main.run (Lwt_multicore.Channel.take b) = Some 3);
  (* Canceling a consumer that has already been handed an item must not lose it:
     the item goes back to the front. Provoked deterministically, as with the
     mutex: the consumer is on another domain, is served, cancels before running
     its loop, and only then runs it. *)
  let c : int Lwt_multicore.Channel.t =
    Lwt_multicore.Channel.create ~capacity:4
  in
  let stage = Atomic.make 0 in
  let consumer =
    Domain.spawn (fun () ->
      let p = Lwt_multicore.Channel.take c in
      Atomic.set stage 1;
      while Atomic.get stage < 2 do
        Domain.cpu_relax ()
      done;
      Lwt.cancel p;
      Lwt_main.run (Lwt_unix.sleep 0.05);
      Lwt.state p)
  in
  while Atomic.get stage < 1 do
    Domain.cpu_relax ()
  done;
  Lwt_main.run (Lwt_multicore.Channel.push c 11);
  Atomic.set stage 2;
  check "the canceled consumer is rejected"
    (match Domain.join consumer with
    | Lwt.Fail Lwt.Canceled -> true
    | _ -> false);
  check "and the item it was handed came back"
    (Lwt_main.run (Lwt_multicore.Channel.take c) = Some 11);
  (* Closing: consumers learn the end, items already there survive, producers
     are refused. *)
  let d : int Lwt_multicore.Channel.t =
    Lwt_multicore.Channel.create ~capacity:2
  in
  Lwt_main.run (Lwt_multicore.Channel.push d 1);
  Lwt_multicore.Channel.close d;
  check "an item pushed before the close is still there"
    (Lwt_main.run (Lwt_multicore.Channel.take d) = Some 1);
  check "then the end is visible"
    (Lwt_main.run (Lwt_multicore.Channel.take d) = None);
  check "and pushing is refused"
    (match Lwt.state (Lwt_multicore.Channel.push d 2) with
    | Lwt.Fail Lwt_multicore.Channel.Closed -> true
    | _ -> false);
  check "closing twice is harmless"
    (match Lwt_multicore.Channel.close d with
    | () -> true
    | exception _ -> false);
  (* A producer waiting for room when the channel closes is rejected, not left
     hanging. *)
  let e : int Lwt_multicore.Channel.t =
    Lwt_multicore.Channel.create ~capacity:1
  in
  Lwt_main.run (Lwt_multicore.Channel.push e 1);
  let waiting = Lwt_multicore.Channel.push e 2 in
  check "the producer is waiting" (Lwt.state waiting = Lwt.Sleep);
  Lwt_multicore.Channel.close e;
  check "closing rejects it"
    (match Lwt.state waiting with
    | Lwt.Fail Lwt_multicore.Channel.Closed -> true
    | _ -> false);
  (* Rendezvous channel (capacity = 0): push waits until a taker arrives, and
     vice versa; canceling a taker makes the woken pusher wait for the next
     taker rather than buffering or dropping the item. *)
  let r : int Lwt_multicore.Channel.t =
    Lwt_multicore.Channel.create ~capacity:0
  in
  check "try_push on empty rendezvous returns Full"
    (Lwt_multicore.Channel.try_push r 1 = `Full);
  let p = Lwt_multicore.Channel.push r 10 in
  check "push waits on rendezvous" (Lwt.state p = Lwt.Sleep);
  check "take completes rendezvous with waiting push"
    (Lwt_main.run (Lwt_multicore.Channel.take r) = Some 10);
  check "push completed on rendezvous" (Lwt_main.run p = ());
  (* Take first, then try_push succeeds directly. *)
  let t = Lwt_multicore.Channel.take r in
  check "try_push hands off to waiting taker on rendezvous"
    (Lwt_multicore.Channel.try_push r 20 = `Ok);
  check "taker received value" (Lwt_main.run t = Some 20);
  (* Cross-domain rendezvous with a canceled taker: pusher must wait for the
     second taker. *)
  let r2 : int Lwt_multicore.Channel.t =
    Lwt_multicore.Channel.create ~capacity:0
  in
  let r2_ready = Atomic.make false in
  let producer =
    Domain.spawn (fun () ->
      Lwt_main.run
        (let p = Lwt_multicore.Channel.push r2 30 in
         Atomic.set r2_ready true; p))
  in
  while not (Atomic.get r2_ready) do
    Domain.cpu_relax ()
  done;
  let canceled_taker = Lwt_multicore.Channel.take r2 in
  Lwt.cancel canceled_taker;
  check "second taker receives item after first taker canceled"
    (Lwt_main.run (Lwt_multicore.Channel.take r2) = Some 30);
  Domain.join producer;
  (* A producer and a taker canceled by one [Lwt.cancel]: the producer pushes
     when it is canceled, and the taker is rejected before that. The item
     stays in the channel. *)
  let c : int Lwt_multicore.Channel.t =
    Lwt_multicore.Channel.create ~capacity:1
  in
  List.iter
    (fun producer_first ->
       let producer, _ = Lwt.task () in
       Lwt.on_cancel producer (fun () ->
         ignore (Lwt_multicore.Channel.try_push c 40));
       let taker = Lwt_multicore.Channel.take c in
       let both = [producer; Lwt.map ignore taker] in
       Lwt.cancel (Lwt.join (if producer_first then both else List.rev both));
       check "the taker is canceled" (Lwt.state taker = Lwt.Fail Lwt.Canceled);
       check "the item canceled with its taker stays in the channel"
         (Lwt_multicore.Channel.try_take c = `Item 40))
    [true; false];
  (* A rendezvous channel keeps a taker for the pusher it woke, even when
     the loop of that pusher is slow to retry: a newcomer does not take it. *)
  let rv : int Lwt_multicore.Channel.t =
    Lwt_multicore.Channel.create ~capacity:0
  in
  let b_loop = Lwt_multicore.Ivar.create () in
  let b =
    Domain.spawn (fun () ->
      Lwt_main.run
        (let p = Lwt_multicore.Channel.push rv 50 in
         (* The push waits for a taker by now. *)
         Lwt_multicore.Ivar.resolve b_loop (Lwt_multicore.Loop.self ());
         Lwt.catch (fun () -> p) (fun _ -> Lwt.return_unit)))
  in
  let l = Lwt_main.run (Lwt_multicore.Ivar.await b_loop) in
  let spinning = Atomic.make false and release = Atomic.make false in
  Lwt_multicore.Loop.post l (fun () ->
    Atomic.set spinning true;
    while not (Atomic.get release) do
      Domain.cpu_relax ()
    done);
  while not (Atomic.get spinning) do
    Domain.cpu_relax ()
  done;
  let taker = Lwt_multicore.Channel.take rv in
  check "a newcomer does not take the taker kept for a woken pusher"
    (Lwt_multicore.Channel.try_push rv 60 = `Full);
  Atomic.set release true;
  check "the taker gets the item of the woken pusher"
    (Lwt_main.run taker = Some 50);
  Lwt_multicore.Channel.close rv;
  Domain.join b;
  if !failures > 0 then exit 1;
  print_endline "bounded channel between loops: ok"
