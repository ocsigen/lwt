(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A program that wrote to Lwt_io.stdout, and then got a Stack_overflow from a
   nested callback, must still exit, and flush its output on the way. The
   exception must not leave the depth of nested callbacks raised: the exit
   hook that flushes Lwt_io.stdout would then wait forever for a deferred
   callback. The expected output is in exit_after_fatal.expected. *)

let () =
  (* If the exit hooks hang, fail instead of blocking the test suite. *)
  ignore
    (Thread.create
       (fun () ->
          Thread.delay 10.;
          prerr_endline "FAILED: the program did not exit";
          Unix._exit 1)
       ())

let () =
  let p, u = Lwt.wait () in
  let q, v = Lwt.wait () in
  Lwt.on_success p (fun () -> Lwt.wakeup v ());
  Lwt.on_success q (fun () -> raise Stack_overflow);
  match
    Lwt_main.run
      (Lwt.bind (Lwt_io.write Lwt_io.stdout "output written before\n")
         (fun () ->
            Lwt.bind (Lwt.pause ()) (fun () -> Lwt.wakeup u (); Lwt.return_unit)))
  with
  | () ->
      prerr_endline "FAILED: Stack_overflow did not escape Lwt_main.run";
      exit 1
  | exception Stack_overflow -> exit 0
