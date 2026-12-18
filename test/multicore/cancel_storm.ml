(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Many waiters canceled in a row, the shape of [Lwt.pick [lock m; timeout]]
   under load. Withdrawing a canceled waiter must not be linear in the queue:
   the bound below is loose, and a quadratic version misses it by an order of
   magnitude. Also checks that the containers still work afterwards, and that
   a queue rarely signaled does not keep its canceled waiters. Needs OCaml 5
   for the library, though it uses one domain. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

let n = 40_000

let timed name f =
  let t0 = Unix.gettimeofday () in
  f ();
  let dt = Unix.gettimeofday () -. t0 in
  check
    (Printf.sprintf "%s: %d cancellations in bounded time (%.2fs)" name n dt)
    (dt < 5.)

let () =
  ignore (Unix.alarm 120);
  let m = Lwt_multicore.Mutex.create () in
  Lwt_main.run (Lwt_multicore.Mutex.lock m);
  timed "mutex" (fun () ->
    let ps = List.init n (fun _ -> Lwt_multicore.Mutex.lock m) in
    List.iter Lwt.cancel ps);
  Lwt_multicore.Mutex.unlock m;
  check "the mutex can be taken after the storm"
    (Lwt_main.run
       (Lwt.pick
          [ Lwt.map (fun () -> true) (Lwt_multicore.Mutex.lock m)
          ; Lwt.map (fun () -> false) (Lwt_unix.sleep 2.) ]));
  let wait_cond c =
    let m = Lwt_multicore.Mutex.create () in
    ignore (Lwt_multicore.Mutex.try_lock m);
    Lwt_multicore.Condition.wait ~mutex:m c
  in
  let c = Lwt_multicore.Condition.create () in
  timed "condition" (fun () ->
    let ps = List.init n (fun _ -> wait_cond c) in
    List.iter Lwt.cancel ps);
  let got = wait_cond c in
  Lwt_multicore.Condition.signal c 42;
  check "a signal after the storm reaches the live waiter"
    (Lwt_main.run got = 42);
  let v = Lwt_multicore.Ivar.create () in
  timed "ivar" (fun () ->
    let ps = List.init n (fun _ -> Lwt_multicore.Ivar.await v) in
    List.iter Lwt.cancel ps);
  let w = Lwt_multicore.Ivar.await v in
  Lwt_multicore.Ivar.resolve v "done";
  check "a resolution after the storm reaches the live waiter"
    (Lwt_main.run w = "done");
  (* Canceled waiters are not kept until a signal comes: cancel many, in
     rounds, with no signal at all, and look at the heap. *)
  let c = Lwt_multicore.Condition.create () in
  let live () = Gc.full_major (); (Gc.quick_stat ()).Gc.live_words in
  let round () =
    let ps = List.init 1000 (fun _ -> wait_cond c) in
    List.iter Lwt.cancel ps
  in
  round ();
  let w0 = live () in
  for _ = 1 to 50 do
    round ()
  done;
  let w1 = live () in
  check "canceled waiters are compacted away without a signal" (w1 - w0 < 10_000);
  (* Waiters served by another domain, and canceled by their own before its
     loop runs: a broadcast from another domain takes them all out of the queue
     and posts their wake-ups here. Their withdrawal must leave the counts
     alone, or the storm that follows is quadratic. No loop runs here until
     the end, which keeps the wake-ups pending, as a busy loop would. *)
  let storm c =
    let t0 = Unix.gettimeofday () in
    let ps = List.init n (fun _ -> wait_cond c) in
    List.iter Lwt.cancel ps;
    Unix.gettimeofday () -. t0
  in
  (* The same storm on a condition whose counts are right, for comparison: an
     absolute bound would be too loose at a size a test can afford, and the
     ratio holds on a slow or loaded machine, or under ThreadSanitizer. *)
  let reference = storm (Lwt_multicore.Condition.create ()) in
  let c = Lwt_multicore.Condition.create () in
  let served = List.init n (fun _ -> wait_cond c) in
  Domain.join (Domain.spawn (fun () -> Lwt_multicore.Condition.broadcast c 0));
  List.iter Lwt.cancel served;
  let after = storm c in
  check
    (Printf.sprintf
       "a storm after served waiters were canceled is as fast as one before (%.3fs against %.3fs)"
       after reference)
    (after < (5. *. reference) +. 0.05);
  let got = wait_cond c in
  Lwt_multicore.Condition.signal c 7;
  check "and the condition still works" (Lwt_main.run got = 7);
  if !failures > 0 then exit 1;
  print_endline "cancellation storms are linear: ok"
