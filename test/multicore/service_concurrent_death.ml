(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A service with [max_concurrency > 1] that dies while several requests are
   in flight: each of them is rejected with the exception, the queued and
   later calls with [Stopped], and [stop] with the exception. Needs other
   domains, hence OCaml 5. *)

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
    (fun () -> Lwt.map (fun v -> Ok v) p)
    (fun e -> Lwt.return (Error e))

let () =
  watchdog 20;
  let open Lwt_multicore in
  let started = Semaphore.create 0 in
  (* Never resolved: requests 1 and 2 stay in flight until the death. *)
  let gate = Ivar.create () in
  let svc =
    Service.create ~max_concurrency:3
      ~init:(fun () -> Lwt.return_unit)
      (fun () n ->
         if n = 0
         then raise Stack_overflow
         else begin
           Semaphore.release started;
           Lwt.map (fun () -> n) (Ivar.await gate)
         end)
  in
  let r1, r2, r0, r3, stopped =
    Lwt_main.run
      (let r1 = outcome (Service.call svc 1) in
       let r2 = outcome (Service.call svc 2) in
       Lwt.bind (Semaphore.acquire started) (fun () ->
         Lwt.bind (Semaphore.acquire started) (fun () ->
           let r0 = outcome (Service.call svc 0) in
           let r3 = outcome (Service.call svc 3) in
           Lwt.bind
             (outcome (Service.stop svc))
             (fun stopped ->
                Lwt.bind r1 (fun r1 ->
                  Lwt.bind r2 (fun r2 ->
                    Lwt.bind r0 (fun r0 ->
                      Lwt.map (fun r3 -> r1, r2, r0, r3, stopped) r3)))))))
  in
  let killed = function Error Stack_overflow -> true | _ -> false in
  check "the first request in flight gets the exception" (killed r1);
  check "the second request in flight gets the exception" (killed r2);
  check "the fatal request gets the exception" (killed r0);
  check "a request after it is rejected with Stopped" (r3 = Error Stopped);
  check "stop gets the exception" (killed stopped);
  if !failures > 0 then exit 1;
  print_endline "a service dying with several requests in flight: ok"
