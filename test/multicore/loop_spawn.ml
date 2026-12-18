(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Loop.spawn and Loop.stop: a loop on a new domain, that runs the work sent to
   it until it is stopped. Needs other domains, hence OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* A hang ends the test: SIGALRM kills it. *)
let watchdog seconds = ignore (Unix.alarm seconds)

let outcome p =
  Lwt_main.run
    (Lwt.catch
       (fun () -> Lwt.map (fun v -> Ok v) p)
       (fun e -> Lwt.return (Error e)))

let () =
  watchdog 20;
  let open Lwt_multicore in
  let s = Loop.spawn () in
  let l = Loop.handle s in
  let here = Domain.self () in
  check "self is current" (Loop.is_current (Loop.self ()));
  check "spawned loop is not current" (not (Loop.is_current l));
  check "equal on same loop" (Loop.equal l (Loop.handle s));
  check "equal on different loops" (not (Loop.equal l (Loop.self ())));
  check "call runs on the spawned loop"
    (outcome (Loop.call l (fun () -> Lwt.return (Domain.self () <> here)))
    = Ok true);
  check "is_current is true on the spawned loop"
    (outcome (Loop.call l (fun () -> Lwt.return (Loop.is_current l))) = Ok true);
  let ran = Atomic.make false in
  check "is_retired is false while running" (not (Loop.is_retired l));
  check "try_post succeeds while running"
    (Loop.try_post l (fun () -> Atomic.set ran true));
  Lwt_main.run (Loop.stop s);
  check "work posted before stop runs" (Atomic.get ran);
  check "is_retired is true after stop" (Loop.is_retired l);
  check "try_post returns false after stop" (not (Loop.try_post l ignore));
  check "a post after stop raises Loop_retired"
    (match Loop.post l ignore with
    | () -> false
    | exception Loop_retired -> true);
  check "stopping again does nothing more" (outcome (Loop.stop s) = Ok ());
  (* with_loop stops and retires the spawned loop on exit. *)
  let captured = ref None in
  let v =
    Lwt_main.run
      (Loop.with_loop (fun h ->
         captured := Some h;
         Loop.call h (fun () -> Lwt.return 123)))
  in
  check "with_loop returns the function's result" (v = 123);
  check "with_loop retires the loop on exit"
    (Loop.is_retired (Option.get !captured));
  (* A call whose promise is still pending when its loop stops. *)
  let s = Loop.spawn () in
  let l = Loop.handle s in
  let started = Atomic.make false in
  let pending =
    Loop.call l (fun () ->
      Atomic.set started true;
      fst (Lwt.wait ()))
  in
  while not (Atomic.get started) do
    Domain.cpu_relax ()
  done;
  Lwt_main.run (Loop.stop s);
  check "a call still pending on a stopped loop is rejected"
    (outcome pending = Error Loop_retired);
  (* Canceling stop does not block the calling loop, and the loop still
     stops: a later stop waits for it. *)
  let s = Loop.spawn () in
  Loop.post (Loop.handle s) (fun () -> Unix.sleepf 0.3);
  let t0 = Unix.gettimeofday () in
  Lwt_main.run (Lwt.pick [Loop.stop s; Lwt_unix.sleep 0.05]);
  check "canceling stop returns at once" (Unix.gettimeofday () -. t0 < 0.25);
  check "a later stop waits for the loop to stop"
    (outcome (Loop.stop s) = Ok () && Loop.is_retired (Loop.handle s));
  (* A loop that dies of an exception. *)
  let s = Loop.spawn () in
  Loop.post (Loop.handle s) (fun () -> raise Stack_overflow);
  check "stopping a dead loop gives its exception"
    (outcome (Loop.stop s) = Error Stack_overflow);
  if !failures > 0 then exit 1;
  print_endline "spawned loops: ok"
