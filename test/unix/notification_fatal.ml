(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A notification handler raises an exception that the filter lets through,
   here Out_of_memory, in the same batch as another notification. The program
   then exits, and the exit hooks run the loop again. The receive has emptied
   the buffer, so the other notification must have been sent again: the exit
   hook waits for it. *)

let () =
  let handled, handle = Lwt.wait () in
  let fatal = Lwt_unix.make_notification (fun () -> raise Out_of_memory) in
  let other = Lwt_unix.make_notification (fun () -> Lwt.wakeup handle ()) in
  Lwt_unix.send_notification fatal;
  Lwt_unix.send_notification other;
  (match Lwt_main.run (Lwt_unix.sleep 1.) with
  | () ->
      prerr_endline "FAILED: Out_of_memory did not escape Lwt_main.run";
      exit 1
  | exception Out_of_memory -> ());
  Lwt_unix.stop_notification fatal;
  Lwt_main.at_exit (fun () ->
    Lwt.pick
      [ Lwt.map
          (fun () -> print_endline "a batch cut short by Out_of_memory: ok")
          handled
      ; Lwt.map
          (fun () ->
             (* Not [exit]: the program is already exiting. *)
             prerr_endline
               "FAILED: the other notification of the batch was lost";
             Unix._exit 1)
          (Lwt_unix.sleep 1.) ]);
  exit 0
