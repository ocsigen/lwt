(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A notification handler calls [exit 0] (the same path as the default
   [Lwt.async_exception_hook] when a signal handler raises) in the same batch
   as another notification. [exit] runs the exit hooks synchronously without
   unwinding [handle_notifications], so the other notification must still be
   delivered when the exit hook runs the loop. *)

let () =
  let handled, handle = Lwt.wait () in
  let exiting = Lwt_unix.make_notification (fun () -> exit 0) in
  let other = Lwt_unix.make_notification (fun () -> Lwt.wakeup handle ()) in
  Lwt_main.at_exit (fun () ->
    Lwt.pick
      [ Lwt.map (fun () -> print_endline "a batch cut short by exit: ok") handled
      ; Lwt.map
          (fun () ->
             (* Not [exit]: the program is already exiting. *)
             prerr_endline
               "FAILED: the other notification of the batch was lost";
             Unix._exit 1)
          (Lwt_unix.sleep 1.) ]);
  Lwt_unix.send_notification exiting;
  Lwt_unix.send_notification other;
  Lwt_main.run (Lwt_unix.sleep 1.);
  prerr_endline "FAILED: exit did not terminate the program";
  exit 1
