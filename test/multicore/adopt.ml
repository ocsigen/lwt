(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* [adopt] gives a local promise that follows a foreign one, without touching
   it from here, whereas binding it directly raises Lwt.Domain_crossing.

   Needs a second domain, hence OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

let () =
  (* A promise made and owned by another domain, still pending. Its resolver
     stays over there. The other domain runs its loop so that it can service
     what adopt posts to it. *)
  let handed : int Lwt.t option Atomic.t = Atomic.make None in
  let other =
    Domain.spawn (fun () ->
      (* No setup: the loop registers when it starts. *)
      let p, u = Lwt.wait () in
      Atomic.set handed (Some p);
      (* Serve our loop for a while: this is where adopt's posted thunk runs,
         and where the promise is resolved. *)
      Lwt_main.run
        (Lwt.bind (Lwt_unix.sleep 0.05) (fun () ->
           Lwt.wakeup u 42; Lwt_unix.sleep 0.2)))
  in
  let rec wait_for_handed () =
    match Atomic.get handed with
    | Some p -> p
    | None -> Domain.cpu_relax (); wait_for_handed ()
  in
  let theirs = wait_for_handed () in
  (* First, binding it directly from here is refused. *)
  check "binding a foreign pending promise is refused"
    (match Lwt.bind theirs (fun v -> Lwt.return v) with
    | _ -> false
    | exception Lwt.Domain_crossing -> true
    | exception _ -> false);
  (* Then adopting it works, and gives an ordinary local promise. *)
  let mine = Lwt_multicore.adopt theirs in
  let got = Lwt_main.run (Lwt.bind mine (fun v -> Lwt.return (v + 1))) in
  check "the adopted promise carries the value" (got = 43);
  Domain.join other;
  (* An already-resolved foreign promise needs no adopting: adopt returns it
     unchanged. *)
  let settled = Domain.join (Domain.spawn (fun () -> Lwt.return 7)) in
  check "a resolved foreign promise is returned as is"
    (Lwt_multicore.adopt settled == settled);
  (* Nor does one of ours. *)
  let ours, _ = Lwt.wait () in
  check "one of our own is returned as is" (Lwt_multicore.adopt ours == ours);
  (* And adopting a promise whose owner has gone is rejected with
     Loop_retired. The owner ran a loop, so it registered, and it was
     retired with its domain. *)
  let orphan =
    Domain.join
      (Domain.spawn (fun () ->
         Lwt_main.run Lwt.return_unit;
         fst (Lwt.wait ())))
  in
  check "a promise whose loop has gone cannot be adopted"
    (match Lwt_main.run (Lwt_multicore.adopt orphan) with
    | _ -> false
    | exception Lwt_multicore.Loop_retired -> true
    | exception _ -> false);
  (* Concurrent adopt and Lwt.state while the owner turns a pending promise
     into a proxy via Lwt.bind: must read the state atomically in one load. *)
  let current : int Lwt.t option Atomic.t = Atomic.make None in
  let done_ = Atomic.make false in
  let owner =
    Domain.spawn (fun () ->
      Lwt_main.run
        (let rec loop i =
           if i = 0
           then Lwt.return_unit
           else
             let p, u = Lwt.wait () in
             let q, v = Lwt.wait () in
             let outer = Lwt.bind q (fun () -> p) in
             Atomic.set current (Some p);
             Lwt.wakeup_later v ();
             Lwt.bind (Lwt.pause ()) (fun () ->
               Lwt.wakeup_later u i;
               Lwt.bind outer (fun _ -> loop (i - 1)))
         in
         loop 500);
      Atomic.set done_ true)
  in
  let proxy_ok = ref true in
  while not (Atomic.get done_) do
    match Atomic.get current with
    | None -> Domain.cpu_relax ()
    | Some p -> (
      match Lwt.state p with
      | Lwt.Return n when n >= 1 && n <= 500 -> ()
      | Lwt.Sleep -> ()
      | _ -> proxy_ok := false)
  done;
  Domain.join owner;
  check "concurrent Lwt.state with make_into_proxy stays sound" !proxy_ok;
  if !failures > 0 then exit 1;
  print_endline "adopt: the owner attaches, we wait locally: ok"
