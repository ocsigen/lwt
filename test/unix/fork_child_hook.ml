(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Lwt_unix.on_fork_child, an internal hook: Lwt_unix.fork calls it in the
   child, in the order the hooks were added, and not in the parent. *)

[@@@alert "-trespassing"]

let () =
  let calls = ref [] in
  Lwt_unix.on_fork_child (fun () -> calls := 1 :: !calls);
  Lwt_unix.on_fork_child (fun () -> calls := 2 :: !calls);
  match Lwt_unix.fork () with
  | 0 -> exit (if !calls = [2; 1] then 0 else 1)
  | pid ->
      let _, status = Unix.waitpid [] pid in
      if status <> Unix.WEXITED 0
      then (
        prerr_endline "FAILED: the hooks did not run in the child, in order";
        exit 1);
      if !calls <> []
      then (
        prerr_endline "FAILED: the hooks ran in the parent";
        exit 1);
      print_endline "on_fork_child: ok"
