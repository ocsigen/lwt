(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* An exit hook of a spawned domain that waits for a value another domain
   resolves needs the inbox of the loop open while it runs. The test is that
   the domain exits: the alarm turns a hang into a failure. Needs other
   domains, hence OCaml 5. *)

let () =
  ignore (Unix.alarm 20);
  Sys.set_signal Sys.sigalrm
    (Sys.Signal_handle
       (fun _ ->
         prerr_endline "FAILED: an exit hook waiting for another domain hung";
         Unix._exit 1));
  (* A spawned domain whose handle is first taken inside its loop, and whose
     exit hook awaits a value another domain resolves. *)
  let v = Lwt_multicore.Ivar.create () in
  let in_hook = Atomic.make false in
  let got = Atomic.make 0 in
  let b =
    Domain.spawn (fun () ->
      Lwt_main.run
        (Lwt.bind (Lwt.pause ()) (fun () ->
           ignore (Lwt_multicore.Loop.self ());
           Lwt.return_unit));
      Lwt_main.at_exit (fun () ->
        Atomic.set in_hook true;
        Lwt.map (fun x -> Atomic.set got x) (Lwt_multicore.Ivar.await v)))
  in
  let resolver =
    Domain.spawn (fun () ->
      while not (Atomic.get in_hook) do
        Domain.cpu_relax ()
      done;
      Lwt_multicore.Ivar.resolve v 7)
  in
  Domain.join b;
  Domain.join resolver;
  if Atomic.get got <> 7
  then begin
    prerr_endline "FAILED: the spawned domain's exit hook did not get the value";
    exit 1
  end;
  print_endline "an exit hook that waits for another domain: ok"
