(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A notification handler raises an exception that the filter lets through, in
   the same batch as the wake-up of the inbox. Lwt_unix sends the rest of the
   batch again, so the inbox is not left waiting for a wake-up that was
   dropped. Otherwise no later work posted to that loop would run. Needs OCaml
   5, like the library. *)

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
  let l = Loop.self () in
  let n = Lwt_unix.make_notification (fun () -> raise Out_of_memory) in
  let ran = ref 0 in
  Lwt_unix.send_notification n;
  Loop.post l (fun () -> incr ran);
  (* [Lwt_main.run] cannot be called again after this exception, but the exit
     hooks still run the loop. *)
  Lwt_main.at_exit (fun () ->
    Lwt.bind (Lwt_unix.sleep 0.1) (fun () ->
      check "the work posted in that batch runs" (!ran = 1);
      Loop.post l (fun () -> incr ran);
      Lwt.map
        (fun () ->
           check "later work runs too" (!ran = 2);
           if !failures > 0 then exit 1;
           print_endline "a batch cut short by an exception: ok")
        (Lwt_unix.sleep 0.1)));
  (try Lwt_main.run (Lwt_unix.sleep 1.) with Out_of_memory -> ());
  Lwt_unix.stop_notification n
