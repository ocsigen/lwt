(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A service whose handler lets through an exception the loop does not catch
   (a Stack_overflow, under the default filter) must reject its calls and
   [stop], not leave them pending. Needs other domains, hence OCaml 5. *)

open Lwt.Infix

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

let within seconds p =
  Lwt.pick
    [ Lwt.map (fun x -> Some x) p
    ; Lwt.map (fun () -> None) (Lwt_unix.sleep seconds) ]

let () =
  ignore (Unix.alarm 30);
  let svc =
    Lwt_multicore.Service.create
      ~init:(fun () -> Lwt.return_unit)
      (fun () n -> if n = 0 then raise Stack_overflow else Lwt.return (n * 2))
  in
  let outcome p =
    Lwt_main.run
      (within 5.
         (Lwt.catch
            (fun () -> p >|= fun _ -> `Answered)
            (function
              | Stack_overflow -> Lwt.return `Stack_overflow
              | Lwt_multicore.Stopped -> Lwt.return `Stopped
              | _ -> Lwt.return `Other)))
  in
  check "a call before the death is answered"
    (outcome (Lwt_multicore.Service.call svc 1) = Some `Answered);
  check "the fatal call is rejected with the exception"
    (outcome (Lwt_multicore.Service.call svc 0) = Some `Stack_overflow);
  check "a later call is rejected with Stopped"
    (outcome (Lwt_multicore.Service.call svc 2) = Some `Stopped);
  check "stop raises the exception that killed the service"
    (outcome (Lwt_multicore.Service.stop svc) = Some `Stack_overflow);
  if !failures > 0 then exit 1;
  print_endline "a dying service: ok"
