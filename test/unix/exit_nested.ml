(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A program that stops inside nested callbacks must still exit, run its exit
   hooks and flush Lwt_io.stdout. Each case runs in a child process, as it ends
   the program. *)

let message = "written by an exit hook"

(* Calls [f] from a callback run by another callback. *)
let nested f =
  let p, u = Lwt.wait () in
  let q, v = Lwt.wait () in
  Lwt.on_success p (fun () -> Lwt.wakeup v ());
  Lwt.on_success q f;
  Lwt.wakeup u ()

(* Name, what the callback does, and the exit status of the child. *)
let cases =
  [ "exit", (fun () -> exit 7), 7
  ; ( "exception in Lwt.async"
    , (fun () -> Lwt.async (fun () -> failwith "boom"))
    , 2 )
  ; "Stack_overflow", (fun () -> raise Stack_overflow), 2
  ; ( "two exceptions in Lwt.async"
    , (fun () ->
        let c = Lwt_condition.create () in
        let fail () =
          Lwt.map (fun () -> failwith "boom") (Lwt_condition.wait c)
        in
        Lwt.async fail;
        Lwt.async fail;
        Lwt_condition.broadcast c ())
    , 2 ) ]

let hang_status = 99

let child f =
  ignore (Thread.create (fun () -> Thread.delay 10.; Unix._exit hang_status) ());
  Lwt_main.at_exit (fun () -> Lwt_io.write Lwt_io.stdout message);
  Lwt_main.run
    (Lwt.bind (Lwt_io.write Lwt_io.stdout "written before exit\n") (fun () ->
       Lwt.bind (Lwt.pause ()) (fun () -> nested f; Lwt.return_unit)))

let contains s sub =
  let n = String.length sub in
  let rec from i =
    i + n <= String.length s && (String.sub s i n = sub || from (i + 1))
  in
  from 0

(* Runs the case in a child; its output includes stderr. *)
let check (name, _, expected) =
  let from_child, to_parent = Unix.pipe ~cloexec:true () in
  let pid =
    Unix.create_process Sys.executable_name
      [|Sys.executable_name; name|]
      Unix.stdin to_parent to_parent
  in
  Unix.close to_parent;
  let ic = Unix.in_channel_of_descr from_child in
  let output = In_channel.input_all ic in
  close_in ic;
  let failure =
    match snd (Unix.waitpid [] pid) with
    | Unix.WEXITED status when status = hang_status -> Some "hangs at exit"
    | Unix.WEXITED status when status = expected ->
        if contains output message
        then None
        else Some "the output of the exit hook is lost"
    | Unix.WEXITED status -> Some (Printf.sprintf "exit status %d" status)
    | Unix.WSIGNALED s | Unix.WSTOPPED s -> Some (Printf.sprintf "signal %d" s)
  in
  match failure with
  | None ->
      Printf.printf "%s in a nested callback: ok\n" name;
      true
  | Some reason ->
      Printf.eprintf "FAILED: %s in a nested callback: %s\n%s\n" name reason
        output;
      false

let () =
  match Sys.argv with
  | [|_; name|] ->
      let _, f, _ = List.find (fun (n, _, _) -> n = name) cases in
      child f
  | _ -> if List.mem false (List.map check cases) then exit 1
