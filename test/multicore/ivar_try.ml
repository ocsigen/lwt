(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Ivar.try_resolve, try_reject, of_value and peek; reject wakes the
   waiters; and a waiter whose callback raises does not keep the others from
   being woken. Needs OCaml 5, like the library. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* A hang ends the test: SIGALRM kills it. *)
let watchdog seconds = ignore (Unix.alarm seconds)

let () =
  watchdog 20;
  let open Lwt_multicore in
  let t = Ivar.create () in
  check "a pending value has no outcome" (Ivar.peek t = None);
  check "the first try_resolve wins" (Ivar.try_resolve t 1);
  check "a second one loses" (not (Ivar.try_resolve t 2));
  check "a try_reject after it loses" (not (Ivar.try_reject t Exit));
  check "peek gives the value" (Ivar.peek t = Some (Ok 1));
  let r = Ivar.create () in
  ignore (Ivar.try_reject r Exit);
  check "peek gives the exception" (Ivar.peek r = Some (Error Exit));
  (* A value made already resolved. *)
  let v0 = Ivar.of_value 10 in
  check "of_value is already resolved" (Ivar.peek v0 = Some (Ok 10));
  check "await on of_value returns immediately"
    (Lwt.state (Ivar.await v0) = Lwt.Return 10);
  (* Domains racing to resolve: exactly one wins. *)
  let race = Ivar.create () in
  let wins = Atomic.make 0 in
  List.iter Domain.join
    (List.init 4 (fun i ->
       Domain.spawn (fun () -> if Ivar.try_resolve race i then Atomic.incr wins)));
  check "exactly one domain wins the race" (Atomic.get wins = 1);
  (* Rejecting wakes the waiters with the exception. *)
  let c = Ivar.create () in
  let w = Ivar.await c in
  Ivar.reject c Exit;
  check "reject wakes a waiter" (Lwt.state w = Lwt.Fail Exit);
  (* The callback of the first waiter raises an exception that the filter
     lets through. The second waiter is still woken, and the exception comes
     out of resolve. *)
  let v = Ivar.create () in
  let w1 = Ivar.await v in
  let w2 = Ivar.await v in
  Lwt.on_success w1 (fun _ -> raise Stack_overflow);
  let escaped =
    match Ivar.resolve v 7 with () -> false | exception Stack_overflow -> true
  in
  check "the exception comes out of resolve" escaped;
  check "the other waiter is woken" (Lwt.state w2 = Lwt.Return 7);
  if !failures > 0 then exit 1;
  print_endline "try_resolve and peek: ok"
