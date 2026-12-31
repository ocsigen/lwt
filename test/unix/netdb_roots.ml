(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* On systems without getprotobyname_r and the like (macOS, Linux with musl),
   the stubs that create the getproto* and getserv* jobs returned with their
   local roots still registered, and the next garbage collection read a dead
   stack frame (#1172). The stubs run whether or not the system's databases
   have the entries, so Not_found is ignored. *)

open Lwt.Syntax

let ignore_not_found f =
  Lwt.catch
    (fun () ->
       let* _ = f () in
       Lwt.return_unit)
    (function Not_found -> Lwt.return_unit | exn -> Lwt.reraise exn)

let rec repeat n f =
  if n = 0
  then Lwt.return_unit
  else
    let* () = ignore_not_found f in
    Gc.full_major ();
    repeat (n - 1) f

let () =
  Lwt_main.run
    (let* () = repeat 100 (fun () -> Lwt_unix.getprotobyname "tcp") in
     let* () = repeat 100 (fun () -> Lwt_unix.getprotobynumber 6) in
     let* () = repeat 100 (fun () -> Lwt_unix.getservbyname "http" "tcp") in
     repeat 100 (fun () -> Lwt_unix.getservbyport 80 "tcp"))
