(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* [Loop.post]: the work runs on the target's domain and can resolve that loop's
   promises, and a retired loop refuses further posts. Work that raises goes
   to Lwt.async_exception_hook, and does not keep the work posted after it
   from running. Loop.self raises once the loop of its domain is retired.

   Needs a second domain, hence OCaml 5, like the library. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

let ran_on = Atomic.make (-1)
let answered = Atomic.make (-1)

let () =
  (* Our own loop's handle, shared with the domain below. *)
  let ours = Lwt_multicore.Loop.self () in
  let us = (Domain.self () :> int) in
  (* A promise of ours, which the posted thunk resolves. The thunk runs here,
     so it may resolve our promises, which no other domain may do. *)
  let waiter, wakener = Lwt.wait () in
  let theirs =
    Domain.spawn (fun () ->
      let them = (Domain.self () :> int) in
      Lwt_multicore.Loop.post ours (fun () ->
        Atomic.set ran_on (Domain.self () :> int);
        Lwt.wakeup wakener (them * 2));
      them)
  in
  let them = Domain.join theirs in
  (* Drain our inbox by running our loop, and take the answer. *)
  let got = Lwt_main.run waiter in
  check "the posted thunk ran on the target's domain" (Atomic.get ran_on = us);
  check "and it resolved the target's own promise" (got = them * 2);
  (* A loop can post to itself. *)
  let self_post =
    Domain.spawn (fun () ->
      let mine = Lwt_multicore.Loop.self () in
      let waiter, wakener = Lwt.wait () in
      Lwt_multicore.Loop.post mine (fun () -> Lwt.wakeup wakener 7);
      Atomic.set answered (Lwt_main.run waiter);
      mine)
  in
  let dead_loop = Domain.join self_post in
  check "a loop drains what it posted to itself" (Atomic.get answered = 7);
  (* And that loop's domain is gone now, so posting to it must fail rather than
     accept work nobody will do. *)
  check "posting to a terminated loop is refused"
    (match Lwt_multicore.Loop.post dead_loop (fun () -> ()) with
    | () -> false
    | exception Lwt_multicore.Loop_retired -> true
    | exception _ -> false);
  (* Posted work that raises: the loop survives, the next work runs, and the
     exception reaches async_exception_hook on that domain. The handle is
     published from inside the loop, once it runs, so that the posts usually
     find it asleep and must wake it up. *)
  let seen = Atomic.make 0 and ran_after = Atomic.make false in
  let handle = Atomic.make None in
  let worker =
    Domain.spawn (fun () ->
      (Lwt.async_exception_hook := fun _ -> Atomic.incr seen);
      let stop, resolve_stop = Lwt.wait () in
      Lwt_main.run
        (Lwt.bind (Lwt.pause ()) (fun () ->
           Atomic.set handle (Some (Lwt_multicore.Loop.self (), resolve_stop));
           stop)))
  in
  let rec get () =
    match Atomic.get handle with
    | Some h -> h
    | None -> Domain.cpu_relax (); get ()
  in
  let loop, resolve_stop = get () in
  Lwt_multicore.Loop.post loop (fun () -> failwith "boom");
  Lwt_multicore.Loop.post loop (fun () ->
    Atomic.set ran_after true; Lwt.wakeup resolve_stop ());
  Domain.join worker;
  check "the work posted after a raising one still ran" (Atomic.get ran_after);
  check "and the exception went to the hook" (Atomic.get seen = 1);
  (* Loop.self in a [Domain.at_exit] callback, once the loop is retired. *)
  let self_after = Atomic.make `None in
  Domain.join
    (Domain.spawn (fun () ->
       (* Registered before Lwt is used here, so it runs after the
          retirement. *)
       Domain.at_exit (fun () ->
         Atomic.set self_after
           (match Lwt_multicore.Loop.self () with
           | _ -> `Returned
           | exception Lwt_multicore.Loop_retired -> `Retired
           | exception _ -> `Other));
       ignore (Lwt_multicore.Loop.self ());
       Lwt_main.run Lwt.return_unit));
  check "Loop.self raises Loop_retired after the retirement"
    (Atomic.get self_after = `Retired);
  if !failures > 0 then exit 1;
  print_endline "Loop.post: work crosses, promises do not: ok"
