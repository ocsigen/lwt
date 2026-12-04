(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* After Lwt_unix.fork, the child drops the notifications that were pending in
   the parent, including the wake-up of the inbox. The inbox sends it again in
   the child, so the work posted before the fork runs there, and later work
   too. Uses fork, hence not on Windows. Needs OCaml 5, like the library. *)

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
  let ran = ref false in
  Loop.post l (fun () -> ran := true);
  match Lwt_unix.fork () with
  | 0 ->
      Lwt_main.run (Lwt_unix.sleep 0.2);
      let later = ref false in
      Loop.post l (fun () -> later := true);
      Lwt_main.run (Lwt_unix.sleep 0.2);
      Unix._exit (if !ran && !later then 0 else 1)
  | child ->
      let _, status = Unix.waitpid [] child in
      check "the inbox works in the child" (status = Unix.WEXITED 0);
      Lwt_main.run (Lwt_unix.sleep 0.1);
      check "the work runs in the parent" !ran;
      if !failures > 0 then exit 1;
      print_endline "the inbox after a fork: ok"
