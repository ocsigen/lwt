(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* [Lwt_multicore.Ivar.t]: each waiting loop gets its own promise, resolved on
   its own domain; several loops can wait for the same value; a rejection
   travels as a rejection; canceling one waiter leaves the others alone; and a
   waiter whose domain has gone is skipped. A promise resolved from the wrong
   domain would raise Lwt.Domain_crossing. Needs a second domain, hence OCaml 5.
   *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* Waits until [n] domains have said, through [counter], that they wait. *)
let wait_for counter n =
  while Atomic.get counter < n do
    Domain.cpu_relax ()
  done

let () =
  (* Two loops waiting for one value, resolved by a third party: us. Each loop
     notes the domain on which its promise is resolved. *)
  let v : int Lwt_multicore.Ivar.t = Lwt_multicore.Ivar.create () in
  let ready = Atomic.make 0 in
  let waiter () =
    Domain.spawn (fun () ->
      let resolved_on = Atomic.make (-1) in
      let p =
        Lwt.map
          (fun x ->
             Atomic.set resolved_on (Domain.self () :> int);
             x)
          (Lwt_multicore.Ivar.await v)
      in
      Atomic.incr ready;
      let got = Lwt_main.run p in
      got, Atomic.get resolved_on, (Domain.self () :> int))
  in
  let a = waiter () in
  let b = waiter () in
  (* Both must be waiting before we resolve, so that neither takes the
     already-settled path. *)
  wait_for ready 2;
  Lwt_multicore.Ivar.resolve v 21;
  let got_a, resolved_on_a, domain_a = Domain.join a in
  let got_b, resolved_on_b, domain_b = Domain.join b in
  check "both loops received the value" (got_a = 21 && got_b = 21);
  check "each promise was resolved on its own domain"
    (resolved_on_a = domain_a && resolved_on_b = domain_b);
  check "and resolving again is refused"
    (match Lwt_multicore.Ivar.resolve v 1 with
    | () -> false
    | exception Invalid_argument _ -> true
    | exception _ -> false);
  (* Awaiting an already-settled value works too, and is immediate. *)
  check "awaiting a settled value is immediate"
    (match Lwt.state (Lwt_multicore.Ivar.await v) with
    | Lwt.Return 21 -> true
    | _ -> false);
  (* A rejection travels as a rejection, to our own loop... *)
  let bad : int Lwt_multicore.Ivar.t = Lwt_multicore.Ivar.create () in
  let waiting = Lwt_multicore.Ivar.await bad in
  Lwt_multicore.Ivar.reject bad Not_found;
  check "a rejection arrives as one"
    (match Lwt.state waiting with Lwt.Fail Not_found -> true | _ -> false);
  (* ...and to the loop of another domain. *)
  let bad_far : int Lwt_multicore.Ivar.t = Lwt_multicore.Ivar.create () in
  let ready_far = Atomic.make 0 in
  let far =
    Domain.spawn (fun () ->
      let p = Lwt_multicore.Ivar.await bad_far in
      Atomic.incr ready_far;
      match Lwt_main.run p with _ -> false | exception Not_found -> true)
  in
  wait_for ready_far 1;
  Lwt_multicore.Ivar.reject bad_far Not_found;
  check "a rejection reaches another domain as one" (Domain.join far);
  (* Canceling one waiter leaves the value and the other waiters alone. *)
  let shared : int Lwt_multicore.Ivar.t = Lwt_multicore.Ivar.create () in
  let mine = Lwt_multicore.Ivar.await shared in
  let ready_other = Atomic.make 0 in
  let other_domain =
    Domain.spawn (fun () ->
      let p = Lwt_multicore.Ivar.await shared in
      Atomic.incr ready_other; Lwt_main.run p)
  in
  wait_for ready_other 1;
  Lwt.cancel mine;
  check "the canceled waiter is rejected with Canceled"
    (match Lwt.state mine with Lwt.Fail Lwt.Canceled -> true | _ -> false);
  check "the value is still pending" (Lwt_multicore.Ivar.peek shared = None);
  Lwt_multicore.Ivar.resolve shared 5;
  check "and the other waiter still gets it" (Domain.join other_domain = 5);
  (* A waiter whose domain has gone is skipped, not an error. *)
  let orphan : int Lwt_multicore.Ivar.t = Lwt_multicore.Ivar.create () in
  Domain.join
    (Domain.spawn (fun () -> ignore (Lwt_multicore.Ivar.await orphan)));
  check "resolving with a departed waiter is not an error"
    (match Lwt_multicore.Ivar.resolve orphan 1 with
    | () -> true
    | exception _ -> false);
  if !failures > 0 then exit 1;
  print_endline "ivars: each loop its own promise: ok"
