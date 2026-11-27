(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* An exit hook that stops a service, from Lwt_main.at_exit on the main
   domain, needs the inbox of the loop open while it runs. The test is that
   the process exits: the alarm turns a hang into a failure. Needs other
   domains, hence OCaml 5. *)

let () =
  ignore (Unix.alarm 20);
  Sys.set_signal Sys.sigalrm
    (Sys.Signal_handle
       (fun _ ->
         prerr_endline "FAILED: an exit hook that stops a service hung";
         Unix._exit 1));
  let svc =
    Lwt_multicore.Service.create
      ~init:(fun () -> Lwt.return_unit)
      (fun () x -> Lwt.return (x * 2))
  in
  let r = Lwt_main.run (Lwt_multicore.Service.call svc 21) in
  if r <> 42
  then (
    prerr_endline "FAILED: the service did not answer";
    exit 1);
  (* The hook runs at the exit of the process, after this function
     returns. *)
  Lwt_main.at_exit (fun () ->
    Lwt.map
      (fun () -> print_endline "an exit hook that stops a service: ok")
      (Lwt_multicore.Service.stop svc))
