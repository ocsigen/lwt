(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* The shared primitives are callable from any domain and any thread. From a
   system thread of the waiter's own domain, such as an Lwt_preemptive worker,
   they must post to the loop, and wake it, rather than resolve on that thread.
   Each wait below would otherwise end only at its timeout. Needs OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* Runs [act] on a system thread of this domain after a short delay, while the
   loop waits for [p]; reports what [p] gave and how long the wait took. *)
let from_a_thread p act =
  let th = Thread.create (fun () -> Thread.delay 0.1; act ()) () in
  let t0 = Unix.gettimeofday () in
  let got =
    Lwt_main.run
      (Lwt.pick
         [Lwt.map Option.some p; Lwt.map (fun () -> None) (Lwt_unix.sleep 3.)])
  in
  Thread.join th;
  got, Unix.gettimeofday () -. t0

let prompt name (got, dt) expected =
  check
    (Printf.sprintf "%s: the loop is woken (%.2fs)" name dt)
    (got = Some expected && dt < 1.5)

let () =
  ignore (Unix.alarm 60);
  let v = Lwt_multicore.Ivar.create () in
  prompt "ivar"
    (from_a_thread (Lwt_multicore.Ivar.await v) (fun () ->
       Lwt_multicore.Ivar.resolve v 42))
    42;
  let m = Lwt_multicore.Mutex.create () in
  Lwt_main.run (Lwt_multicore.Mutex.lock m);
  prompt "mutex"
    (from_a_thread
       (Lwt.map (fun () -> "locked") (Lwt_multicore.Mutex.lock m))
       (fun () -> Lwt_multicore.Mutex.unlock m))
    "locked";
  let s = Lwt_multicore.Channel.create ~capacity:1 in
  prompt "channel"
    (from_a_thread (Lwt_multicore.Channel.take s) (fun () ->
       ignore (Lwt_multicore.Channel.try_push s 7)))
    (Some 7);
  (* And from an Lwt_preemptive worker, the main use case. *)
  let v = Lwt_multicore.Ivar.create () in
  let t0 = Unix.gettimeofday () in
  let got =
    Lwt_main.run
      (let wait = Lwt_multicore.Ivar.await v in
       let worker =
         Lwt_preemptive.detach
           (fun () ->
              Thread.delay 0.1;
              Lwt_multicore.Ivar.resolve v "done")
           ()
       in
       Lwt.bind
         (Lwt.pick
            [ Lwt.map Option.some wait
            ; Lwt.map (fun () -> None) (Lwt_unix.sleep 3.) ])
         (fun got -> Lwt.map (fun () -> got) worker))
  in
  let dt = Unix.gettimeofday () -. t0 in
  check
    (Printf.sprintf "from a Lwt_preemptive worker (%.2fs)" dt)
    (got = Some "done" && dt < 1.5);
  (* A system thread resolving a waiter before Lwt_main.run starts must still
     post to the inbox rather than resolving directly on the worker thread. *)
  let main_tid = Thread.id (Thread.self ()) in
  let wrong_thread = ref false in
  for _ = 1 to 200 do
    let v = Lwt_multicore.Ivar.create () in
    let wait = Lwt_multicore.Ivar.await v in
    Lwt.on_success wait (fun () ->
      if Thread.id (Thread.self ()) <> main_tid then wrong_thread := true);
    let th = Thread.create (fun () -> Lwt_multicore.Ivar.resolve v ()) () in
    Lwt_main.run wait; Thread.join th
  done;
  check "callbacks never run on another system thread before Lwt_main.run"
    (not !wrong_thread);
  if !failures > 0 then exit 1;
  print_endline "resolving from a system thread of the loop's domain: ok"
