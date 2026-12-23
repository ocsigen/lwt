(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Lwt_direct.spawn resolves its promise from a Lwt_main enter hook, and
   Lwt_main.run decides whether to block in Lwt_engine.iter only after running
   those hooks. A task that finishes without suspending on a pending promise
   must therefore still leave the loop a reason to wake up, or Lwt_main.run
   blocks on a promise that is already resolved.

   Each case gets its own Lwt_main.run with nothing else pending, which is what
   makes the engine block. A watchdog thread ends the program if one hangs. *)

let hang_status = 99

let cases =
  [ ("no await", fun () -> 42)
  ; ("await a resolved promise", fun () -> Lwt_direct.await (Lwt.return 42))
  ; ("yield only", fun () -> Lwt_direct.yield (); 42)
  ; ( "await a pending promise"
    , fun () ->
        Lwt_direct.await (Lwt_unix.sleep 1e-6);
        42 ) ]

let () =
  ignore
    (Thread.create (fun () -> Thread.delay 10.; Unix._exit hang_status) ()
     : Thread.t);
  List.iter
    (fun (name, body) ->
       Printf.printf "%s: %!" name;
       assert (Lwt_main.run (Lwt_direct.spawn body) = 42);
       print_endline "ok")
    cases
