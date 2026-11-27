(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* [Lwt.pick] over waits on several channels or mutexes. Served by another
   domain while the loop is busy, they are resolved one at a time, so the
   losers are canceled first and nothing is lost. Served by their own loop in
   one callback, they are all resolved before [pick] cancels the losers, as
   with Lwt_mvar: a loser holds its item or its mutex, and its state says so.
   Needs other domains, hence OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* A hang ends the test: SIGALRM kills it. *)
let watchdog seconds = ignore (Unix.alarm seconds)

open Lwt_multicore

(* Runs [pick] on another loop, keeps that loop busy while [serve] runs here,
   and returns what [pick] gave. *)
let pick_while_busy pick serve =
  let other = Loop.spawn () in
  let result = Ivar.create () in
  let started = Ivar.create () in
  Loop.post (Loop.handle other) (fun () ->
    Lwt.async (fun () -> Lwt.map (Ivar.resolve result) (pick ()));
    Ivar.resolve started ());
  Lwt_main.run (Ivar.await started);
  let busy = Atomic.make false and release = Atomic.make false in
  Loop.post (Loop.handle other) (fun () ->
    Atomic.set busy true;
    while not (Atomic.get release) do
      Domain.cpu_relax ()
    done);
  while not (Atomic.get busy) do
    Domain.cpu_relax ()
  done;
  serve ();
  Atomic.set release true;
  let v = Lwt_main.run (Ivar.await result) in
  Lwt_main.run (Loop.stop other);
  v

let () =
  watchdog 20;
  let a = Channel.create ~capacity:4 and b = Channel.create ~capacity:4 in
  let got =
    pick_while_busy
      (fun () -> Lwt.pick [Channel.take a; Channel.take b])
      (fun () ->
         ignore (Channel.try_push a 1);
         ignore (Channel.try_push b 2))
  in
  check "pick over two takes gets the first item" (got = Some 1);
  check "the other item goes back to its channel"
    (Channel.length a = 0 && Channel.length b = 1);
  let m1 = Mutex.create () and m2 = Mutex.create () in
  check "locked" (Mutex.try_lock m1 && Mutex.try_lock m2);
  let got =
    pick_while_busy
      (fun () ->
         Lwt.pick
           [ Lwt.map (fun () -> 1) (Mutex.lock m1)
           ; Lwt.map (fun () -> 2) (Mutex.lock m2) ])
      (fun () -> Mutex.unlock m1; Mutex.unlock m2)
  in
  check "pick over two locks gets the first mutex" (got = 1);
  check "the other mutex is unlocked"
    (Mutex.is_locked m1 && not (Mutex.is_locked m2));
  (* The same, served by the loop of the waits, in one callback. *)
  let a = Channel.create ~capacity:4 and b = Channel.create ~capacity:4 in
  let ta = Channel.take a and tb = Channel.take b in
  let got =
    Lwt_main.run
      (let winner = Lwt.pick [ta; tb] in
       Lwt.async (fun () ->
         Lwt.map
           (fun () ->
              ignore (Channel.try_push a 1);
              ignore (Channel.try_push b 2))
           (Lwt.pause ()));
       winner)
  in
  check "same loop: pick over two takes gets the first item" (got = Some 1);
  check "same loop: the loser holds the other item"
    (Lwt.state tb = Lwt.Return (Some 2)
    && Channel.length a = 0
    && Channel.length b = 0);
  let m1 = Mutex.create () and m2 = Mutex.create () in
  check "locked" (Mutex.try_lock m1 && Mutex.try_lock m2);
  let l1 = Mutex.lock m1 and l2 = Mutex.lock m2 in
  Lwt_main.run
    (let winner = Lwt.pick [l1; l2] in
     Lwt.async (fun () ->
       Lwt.map (fun () -> Mutex.unlock m1; Mutex.unlock m2) (Lwt.pause ()));
     winner);
  check "same loop: the loser holds its mutex"
    (Lwt.state l1 = Lwt.Return () && Lwt.state l2 = Lwt.Return ());
  List.iter2
    (fun l m -> if Lwt.state l = Lwt.Return () then Mutex.unlock m)
    [l1; l2] [m1; m2];
  check "same loop: unlocking by state frees both"
    ((not (Mutex.is_locked m1)) && not (Mutex.is_locked m2));
  if !failures > 0 then exit 1;
  print_endline "pick: ok"
