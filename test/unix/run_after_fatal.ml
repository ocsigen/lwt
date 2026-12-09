(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Lwt_main.run can be called again after an exception that the filter lets
   through, such as Stack_overflow, has escaped it. The exception comes from a
   callback run inside a nested wake-up, or from a deferred callback.
   Afterwards, callbacks must still run: otherwise the resolution loop would
   stay entered, and they would be deferred forever. Lwt.with_value restores
   the storage after such an exception too. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* Resolving the first of [n] promises resolves the next one from its
   callback, and so on, so the callbacks nest [n] deep. From some depth on,
   Lwt defers them, and runs them when it leaves the outermost callback.
   [last] is the callback of the last promise. *)
let chain n last =
  let first, u = Lwt.wait () in
  let rec link p k =
    if k = 0
    then Lwt.on_success p last
    else
      let q, v = Lwt.wait () in
      Lwt.on_success p (fun () -> Lwt.wakeup_later v ());
      link q (k - 1)
  in
  link first n; u

(* Runs [f] from a callback of the loop, and checks that its exception
   escapes [Lwt_main.run]. *)
let escapes name f =
  let escaped =
    match
      Lwt_main.run (Lwt.bind (Lwt.pause ()) (fun () -> f (); Lwt_unix.sleep 1.))
    with
    | () -> false
    | exception Stack_overflow -> true
  in
  check name escaped

let callbacks_still_run () =
  let ran = ref false in
  let r, w = Lwt.wait () in
  Lwt.on_success r (fun () -> ran := true);
  Lwt.wakeup_later w ();
  check "Lwt.wakeup_later runs its callbacks" !ran;
  let ran = ref false in
  Lwt.wakeup_later (chain 100 (fun () -> ran := true)) ();
  check "deferred callbacks run" !ran;
  let again = Lwt_main.run (Lwt.map (fun () -> true) (Lwt_unix.sleep 0.01)) in
  check "Lwt_main.run can be called again" again

let storage_restored () =
  let key = Lwt.new_key () in
  (match Lwt.with_value key (Some ()) (fun () -> raise Stack_overflow) with
  | () -> ()
  | exception Stack_overflow -> ());
  check "Lwt.with_value restores the storage" (Lwt.get key = None)

let () =
  let p, u = Lwt.wait () in
  let q, v = Lwt.wait () in
  (* Resolving [p] resolves [q] from inside its callback, whose own callback
     raises. *)
  Lwt.on_success p (fun () -> Lwt.wakeup v ());
  Lwt.on_success q (fun () -> raise Stack_overflow);
  escapes "the exception of a nested callback escapes Lwt_main.run" (fun () ->
    Lwt.wakeup u ());
  callbacks_still_run ();
  let u = chain 100 (fun () -> raise Stack_overflow) in
  escapes "the exception of a deferred callback escapes Lwt_main.run" (fun () ->
    Lwt.wakeup_later u ());
  callbacks_still_run ();
  storage_restored ();
  if !failures > 0 then exit 1;
  print_endline "Lwt_main.run after a runtime exception: ok"
