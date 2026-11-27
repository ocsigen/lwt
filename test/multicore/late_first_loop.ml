(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A domain that used Lwt but never ran a loop runs its first one in a
   [Domain.at_exit] callback, after the retirement. The hook that registers
   every loop as it starts must not keep it from running. Needs other domains,
   hence OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

let () =
  ignore (Unix.alarm 20);
  (* Links the library, so that its hook runs. *)
  ignore (Lwt_multicore.Loop.is_current : Lwt_multicore.Loop.t -> bool);
  (* A domain that never ran a loop, then runs one in a late callback. *)
  let result = Atomic.make (-1) in
  let d =
    Domain.spawn (fun () ->
      Domain.at_exit (fun () ->
        Atomic.set result
          (match Lwt_main.run (Lwt.return 7) with v -> v | exception _ -> -2));
      (* Uses Lwt on this domain, without running a loop. *)
      Lwt_main.at_exit (fun () -> Lwt.return_unit))
  in
  Domain.join d;
  check "a first loop in a late callback runs" (Atomic.get result = 7);
  if !failures > 0 then exit 1;
  print_endline "a first loop after the retirement: ok"
