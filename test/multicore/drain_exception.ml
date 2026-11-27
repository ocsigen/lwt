(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Work posted to a loop runs even if earlier work ended the loop with an
   exception that the filter lets through, or with an exception that
   Lwt.async_exception_hook raised. The drain has used the wake-up, so
   otherwise the rest of the inbox would wait for another post. Needs OCaml 5,
   like the library. *)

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
  let l = Lwt_multicore.Loop.self () in
  (* The hook raises the exception of the work, which ends the loop. *)
  let hook = !Lwt.async_exception_hook in
  (Lwt.async_exception_hook := fun exn -> raise exn);
  let ran = ref false in
  Lwt_multicore.Loop.post l (fun () -> raise Exit);
  Lwt_multicore.Loop.post l (fun () -> ran := true);
  (try Lwt_main.run (Lwt_unix.sleep 2.) with Exit -> ());
  Lwt.async_exception_hook := hook;
  Lwt_main.run (Lwt_unix.sleep 0.3);
  check "the work after an exception of the hook runs at the next run" !ran;
  (* [Lwt_main.run] cannot be called again after this exception, but the exit
     hooks still run the loop. *)
  let ran = ref false in
  Lwt_main.at_exit (fun () ->
    Lwt.map
      (fun () ->
         check "the work after a fatal exception runs at exit" !ran;
         if !failures > 0 then exit 1;
         print_endline "work after a fatal exception: ok")
      (Lwt_unix.sleep 0.3));
  Lwt_multicore.Loop.post l (fun () -> raise Stack_overflow);
  Lwt_multicore.Loop.post l (fun () -> ran := true);
  try Lwt_main.run (Lwt_unix.sleep 2.) with Stack_overflow -> ()
