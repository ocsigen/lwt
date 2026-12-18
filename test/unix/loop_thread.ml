(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Lwt_main.running_on_same_thread_as_loop, an internal function: true on the
   thread that runs the loop, and on any thread while no loop runs; false on
   another thread of the domain while the loop runs. *)

[@@@alert "-trespassing"]

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

let () =
  check "true while no loop runs" (Lwt_main.running_on_same_thread_as_loop ());
  let inside, other =
    Lwt_main.run
      (Lwt.bind (Lwt.pause ()) (fun () ->
         let inside = Lwt_main.running_on_same_thread_as_loop () in
         let other = ref true in
         let t =
           Thread.create
             (fun () -> other := Lwt_main.running_on_same_thread_as_loop ())
             ()
         in
         Thread.join t;
         Lwt.return (inside, !other)))
  in
  check "true on the thread of the loop" inside;
  check "false on another thread while the loop runs" (not other);
  check "true again once the loop has returned"
    (Lwt_main.running_on_same_thread_as_loop ());
  let t =
    Thread.create
      (fun () ->
         check "true on another thread with no loop"
           (Lwt_main.running_on_same_thread_as_loop ()))
      ()
  in
  Thread.join t;
  if !failures > 0 then exit 1;
  print_endline "running_on_same_thread_as_loop: ok"
