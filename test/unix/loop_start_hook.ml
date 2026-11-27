(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Lwt_main.on_loop_start, an internal hook: called at once for a loop already
   running on the calling domain, and a hook that raises fails the run without
   leaving the loop marked as running. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

let hook () =
  let called = ref false in
  (* Added from inside the loop, not in the argument of [run], which is
     evaluated before the loop starts. *)
  Lwt_main.run
    (Lwt.map
       (fun () ->
          (Lwt_main.on_loop_start [@alert "-trespassing"]) (fun () ->
            called := true))
       (Lwt.pause ()));
  check "a hook added while a loop runs is called at once" !called;
  let raise_once = ref true in
  (Lwt_main.on_loop_start [@alert "-trespassing"]) (fun () ->
    if !raise_once
    then (
      raise_once := false;
      raise Exit));
  check "a raising hook fails the run"
    (match Lwt_main.run Lwt.return_unit with
    | () -> false
    | exception Exit -> true);
  check "the next run is not taken for a nested call"
    (match Lwt_main.run Lwt.return_unit with
    | () -> true
    | exception _ -> false)

let () =
  hook ();
  if !failures > 0 then exit 1;
  print_endline "the loop-start hook: ok"
