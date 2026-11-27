(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* This module is part of the Lwt packages, so it may use the per-domain
   layer. *)
[@@@alert "-trespassing"]

module Lwt_dls = Lwt_dls

[@@@alert "+trespassing"]

(* Multi-producer, single-consumer: any domain posts, the owning loop drains.
   Saturn's queue is lock-free, and its [close] makes a post to a terminated
   loop fail. *)
module Inbox = Saturn.Single_consumer_queue

(* What is posted to a loop: the work, and what to do if the loop is retired
   before it runs. [abandon] gives back what [run] would have handed over, if
   anything. *)
type job = {run : unit -> unit; abandon : unit -> unit}

(* A drain pushes a fresh [Mark (ref ())] into the inbox so it stops at what
   was already queued. A mutable allocation cannot be hoisted or merged across
   drains by the compiler. *)
type inbox_item = Job of job | Mark of unit ref

(* A promise of this loop that another loop follows: what to do if this loop
   is retired first, and if the follower cancels. *)
type followed = {on_retire : unit -> unit; on_cancel : unit -> unit}

type loop =
  { domain_id : int (* The domain of this loop, which owns its promises. *)
  ; inbox : inbox_item Inbox.t
  ; armed : bool Atomic.t
    (* Whether a wake-up has already been sent. Thanks to it, N posts before the
       loop drains send one notification, instead of N notifications (each
       through the process-wide table of notifiers) and N-1 empty drains. The
       drain clears it before it pops, so that a later post sends a new one. *)
  ; notification : Lwt_unix.notification
    (* Wakes this loop: a notification id names the channel of the domain that
       created it, so sending it from anywhere wakes the right loop. *)
  ; retired : bool Atomic.t
    (* Set when the loop is retired, before its inbox is closed. *)
  ; followed : (int, followed) Hashtbl.t
    (* The promises of this loop that another loop follows, still pending and
       not canceled. Touched only on this loop's domain. *)
  }

exception Loop_retired

(* Runs on the owning loop, from its notification handler, so the work runs on
   the right domain with nothing held. [wake_again] sends a new wake-up to this
   loop. *)
let drain inbox armed ~wake_again =
  Atomic.set armed false;
  (* A drain runs only what was in the inbox when it began. Work posted
     meanwhile goes after this mark, to the next drain, so that I/O and timers
     run in between. The post of that work has already sent the wake-up for
     the next drain. The mark is a fresh ref for each drain: a mark left in
     the inbox by a drain that an exception ended must not be taken for this
     one. *)
  let mark = ref () in
  (try Inbox.push inbox (Mark mark) with Inbox.Closed -> ());
  let rec go () =
    match Inbox.pop_opt inbox with
    | Some (Mark r) when r == mark -> ()
    | Some (Mark _) -> go ()
    | Some (Job job) ->
        (* As with an Lwt callback, the exception goes to
           [Lwt.async_exception_hook] and the rest of the inbox is run. *)
        (try job.run ()
         with exn when Lwt.Exception_filter.run exn ->
           !Lwt.async_exception_hook exn);
        go ()
    | None -> ()
    | exception Inbox.Closed -> ()
  in
  (* An exception that the filter lets through (by default, a runtime
     exception), or one that the hook raises, ends the loop. The rest of the
     inbox would then wait for a wake-up that this drain has already used. A
     new one lets the next run of the loop take it. *)
  try go ()
  with exn ->
    let bt = Printexc.get_raw_backtrace () in
    wake_again ();
    Printexc.raise_with_backtrace exn bt

(* The loop is gone: each item it has not run is abandoned with its own
   [abandon]. Runs on the retiring domain, and touches none of its promises. *)
let abandon_all inbox =
  let rec go () =
    match Inbox.pop_opt inbox with
    | Some (Mark _) -> go ()
    | Some (Job job) ->
        (try job.abandon () with exn -> !Lwt.async_exception_hook exn);
        go ()
    | None -> ()
    | exception Inbox.Closed -> ()
  in
  go ()

(* After the push, and outside it: the notification is a system call, and the
   work must be visible before the wake-up. Only the first post since the last
   drain sends a notification. If it fails, the next post tries again. *)
let arm armed notification =
  if not (Atomic.exchange armed true)
  then (
    try Lwt_unix.send_notification notification
    with exn ->
      let bt = Printexc.get_raw_backtrace () in
      Atomic.set armed false;
      Printexc.raise_with_backtrace exn bt)

let wake_up loop = arm loop.armed loop.notification

let post loop job =
  (try Inbox.push loop.inbox (Job job) with Inbox.Closed -> raise Loop_retired);
  wake_up loop

(* The promises this loop follows for others are still pending, and the loop is
   retired, so nobody will resolve them: their followers are told. *)
let give_up_followed l =
  let pending = Hashtbl.fold (fun _ f acc -> f :: acc) l.followed [] in
  Hashtbl.reset l.followed;
  List.iter
    (fun f -> try f.on_retire () with exn -> !Lwt.async_exception_hook exn)
    pending

(* Runs when the loop is retired, after its exit hooks, which may still need
   the inbox. Closing the inbox makes a later [Loop.post] fail instead of
   dropping work. The work left in it is abandoned, the followers of pending
   promises are told, and the notification is removed. *)
let retire_loop l =
  Atomic.set l.retired true;
  Inbox.close l.inbox;
  abandon_all l.inbox;
  give_up_followed l;
  Lwt_unix.stop_notification l.notification

(* The loop of the main domain, once made: [Lwt_unix.fork] runs with a single
   domain, so this is the only loop a child of a fork can have. *)
let main_loop : loop option Atomic.t = Atomic.make None

let self_slot : loop Lwt_dls.t =
  Lwt_dls.new_key (fun () ->
    (* After the retirement, a loop could not be woken. *)
    if (Lwt_unix.notification_channel_closed [@alert "-trespassing"]) ()
    then raise Loop_retired;
    let domain_id = (Domain.self () :> int) in
    let inbox = Inbox.create () in
    let armed = Atomic.make false in
    let wake_again = ref ignore in
    let notification =
      Lwt_unix.make_notification (fun () ->
        drain inbox armed ~wake_again:!wake_again)
    in
    (wake_again := fun () -> arm armed notification);
    let l =
      { domain_id
      ; inbox
      ; notification
      ; armed
      ; retired = Atomic.make false
      ; followed = Hashtbl.create 8 }
    in
    (Lwt_unix.at_loop_exit [@alert "-trespassing"]) (fun () -> retire_loop l);
    if Lwt_dls.is_main_domain () then Atomic.set main_loop (Some l);
    l)

let self () =
  let l = Lwt_dls.get self_slot in
  if Atomic.get l.retired then raise Loop_retired;
  l

(* A child of a fork lost the wake-up that was pending in the parent, if any.
   The work in its inbox is a copy of the parent's, and runs in the child too,
   which keeps the memory of the child consistent. *)
let () =
  (Lwt_unix.on_fork_child [@alert "-trespassing"]) (fun () ->
    match Atomic.get main_loop with
    | Some l when Atomic.get l.armed ->
        Lwt_unix.send_notification l.notification
    | Some _ | None -> ())

(* [Loop.post] hands nothing over, so there is nothing to give back. *)
let post_work loop f = post loop {run = f; abandon = ignore}

(* +-----------------------------------------------------------------+
   | Following a promise of another loop                             |
   +-----------------------------------------------------------------+ *)

(* Keys of the followed promises in their loops' tables. Made by the follower,
   so that it can name the promise when it cancels. *)
let follow_keys = Atomic.make 0

(* [follow ~send ~cancel start] runs [start ()] on the loop that [send]
   posts to, and gives back the outcome of the promise it returns as a local
   promise. The answer is posted to the follower's loop, which resolves its own
   promise: nothing is shared, so no lock. A late answer, after a
   cancellation, is dropped by [Lwt.wakeup_result], which does nothing on a
   canceled promise.

   Over there, the promise is kept in the loop's table until it is resolved,
   the loop is retired (the follower gets [Loop_retired]), or the follower
   cancels (the promise is canceled too if [cancel]). The first of the three
   removes the entry, and the others then do nothing: the promise may still be
   resolved after the retirement, by a [Domain.at_exit] callback for
   instance.

   The promise is rejected with [Loop_retired] at once if the target loop is
   already retired, or if the loop of the caller is: the answer could not come
   back. *)
let follow ~send ~cancel start =
  match self () with
  | exception Loop_retired -> Lwt.fail Loop_retired
  | follower -> (
      let mine, u = Lwt.task () in
      let key = Atomic.fetch_and_add follow_keys 1 in
      (* Cleared when the follower cancels, so that work not started yet is not
         started at all. *)
      let wanted = Atomic.make true in
      (* Runs over there, and resolves [mine] here. The follower's loop may be
         gone, and then nobody waits. *)
      let answer outcome =
        try
          post follower
            { run = (fun () -> Lwt.wakeup_later_result u outcome)
            ; abandon = ignore }
        with Loop_retired -> ()
      in
      let run () =
        if Atomic.get wanted
        then begin
          let here = self () in
          (* An exception that the filter lets through ends this loop, past the
             drain: answer first, or the follower would wait forever. *)
          let p =
            try start ()
            with exn ->
              let bt = Printexc.get_raw_backtrace () in
              answer (Error exn);
              Printexc.raise_with_backtrace exn bt
          in
          Hashtbl.replace here.followed key
            { on_retire = (fun () -> answer (Error Loop_retired))
            ; on_cancel = (fun () -> if cancel then Lwt.cancel p) };
          let settle outcome =
            if Hashtbl.mem here.followed key
            then (
              Hashtbl.remove here.followed key;
              answer outcome)
          in
          (* [Lwt.on_any] may raise [Lwt.Domain_crossing] if [start] returned a
             pending promise owned by another domain. Clean up and reject the
             caller rather than leaking the entry and hanging. *)
          try Lwt.on_any p (fun v -> settle (Ok v)) (fun e -> settle (Error e))
          with exn ->
            let bt = Printexc.get_raw_backtrace () in
            settle (Error exn);
            if not (Lwt.Exception_filter.run exn)
            then Printexc.raise_with_backtrace exn bt
        end
      in
      match send {run; abandon = (fun () -> answer (Error Loop_retired))} with
      | exception Loop_retired -> Lwt.fail Loop_retired
      | () ->
          (* Posted after [run] by the same sender, so it runs after it. *)
          Lwt.on_cancel mine (fun () ->
            Atomic.set wanted false;
            let withdraw () =
              let here = self () in
              match Hashtbl.find_opt here.followed key with
              | Some f ->
                  Hashtbl.remove here.followed key;
                  f.on_cancel ()
              | None -> ()
            in
            try send {run = withdraw; abandon = ignore}
            with Loop_retired -> ());
          mine)

let call loop f =
  follow ~send:(post loop) ~cancel:true (fun () -> Lwt.apply f ())

module Loop = struct
  type t = loop

  let self = self
  let equal a b = a.domain_id = b.domain_id
  let is_current l = l.domain_id = (Domain.self () :> int)
  let is_retired l = Atomic.get l.retired
  let post = post_work

  let try_post loop f =
    match post_work loop f with () -> true | exception Loop_retired -> false

  let call = call
end
