(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A service that dies while it waits for a request, after a request was
   handed to it but before its loop took it. The request is in the inbox of
   the dead loop, so the channel no longer has it. Its call must still be
   rejected, with Stopped since it did not run, rather than stay pending
   forever. This is checked twice: when the request is given back as the
   loop is retired, and when an exit hook of the service domain runs a loop
   that takes it. [dispose] must not run then, on the state of a dead
   service. Needs other domains, hence OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* A hang ends the test: SIGALRM kills it. *)
let watchdog seconds = ignore (Unix.alarm seconds)

let outcome p =
  Lwt.catch
    (fun () -> Lwt.map (fun _ -> `Answered) p)
    (function
      | Stack_overflow -> Lwt.return `Stack_overflow
      | Lwt_multicore.Stopped -> Lwt.return `Stopped
      | _ -> Lwt.return `Other)

let dies_while_idle ~exit_hook =
  let service_loop = Atomic.make None in
  let disposed = Atomic.make false in
  let svc =
    Lwt_multicore.Service.create
      ~init:(fun () ->
        if exit_hook then Lwt_main.at_exit Lwt.pause;
        Lwt.return_unit)
      ~dispose:(fun () -> Atomic.set disposed true; Lwt.return_unit)
      (fun () x ->
         if x = 0
         then Atomic.set service_loop (Some (Lwt_multicore.Loop.self ()));
         Lwt.return x)
  in
  let call, stop =
    Lwt_main.run
      (Lwt.bind (Lwt_multicore.Service.call svc 0) (fun _ ->
         (* The service now waits in [take]. A job holds its loop until the
            next request has been handed to it, then kills the loop. *)
         let spinning = Atomic.make false and handed = Atomic.make false in
         let l = Option.get (Atomic.get service_loop) in
         Lwt_multicore.Loop.post l (fun () ->
           Atomic.set spinning true;
           while not (Atomic.get handed) do
             Domain.cpu_relax ()
           done;
           raise Stack_overflow);
         (* Once the job runs, the service waits in [take]: it went back to it
            right after answering the first request. *)
         while not (Atomic.get spinning) do
           Domain.cpu_relax ()
         done;
         let call = outcome (Lwt_multicore.Service.call svc 1) in
         Atomic.set handed true;
         Lwt.bind call (fun call ->
           Lwt.map
             (fun stop -> call, stop)
             (outcome (Lwt_multicore.Service.stop svc)))))
  in
  let case = if exit_hook then " (exit hook)" else "" in
  check ("the call handed to the dead loop is rejected" ^ case) (call = `Stopped);
  check ("stop is rejected with the exception" ^ case) (stop = `Stack_overflow);
  check ("dispose did not run" ^ case) (not (Atomic.get disposed))

let () =
  watchdog 20;
  dies_while_idle ~exit_hook:false;
  dies_while_idle ~exit_hook:true;
  if !failures > 0 then exit 1;
  print_endline "a service that dies while idle: ok"
