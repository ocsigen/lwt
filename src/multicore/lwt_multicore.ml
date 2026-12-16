(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* This module is part of the Lwt packages, so it may use the per-domain layer,
   and [Lwt.Private] to find the owner of a promise, for [adopt]. *)
[@@@alert "-trespassing"]

module Lwt_dls = Lwt_dls
module Private = Lwt.Private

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

(* The loops by domain, for [adopt], which must reach the loop of a promise's
   owner. Every loop registers when it starts (see below), and work for a
   domain whose loop has not started yet waits for it. Domain ids are never
   reused, so [Retired] is exact. An entry is never removed. For a retired
   loop, it is a few words. For a domain that never runs a loop, it keeps all
   the work posted to it. *)
type entry =
  | Running of loop
  | Waiting of job list (* Newest first. *)
  | Retired

let registry : (int, entry) Hashtbl.t = Hashtbl.create 8
let registry_mutex = Mutex.create ()

(* The lock is released even if [f] raises: the table may grow, which is a
   large allocation. The other critical sections of this module allocate only
   small blocks, and do not guard against an asynchronous exception, such as
   [Out_of_memory] or [Break]: it would leave their lock taken. The decision is
   taken under the lock, and acted on after it. *)
let with_registry f =
  Mutex.lock registry_mutex;
  match f () with
  | v ->
      Mutex.unlock registry_mutex;
      v
  | exception exn ->
      let bt = Printexc.get_raw_backtrace () in
      Mutex.unlock registry_mutex;
      Printexc.raise_with_backtrace exn bt

(* Runs on the loop's own domain, normally once: [Running existing] is found
   only if two threads of the domain created the handle at the same time, in
   which case we keep [existing] rather than replacing it. The work that was
   waiting for the loop goes into its inbox oldest first, under the lock, so
   that work posted once the loop is [Running] comes after it. Only the wake-up
   is outside. *)
let register l =
  let outcome =
    with_registry (fun () ->
      match Hashtbl.find_opt registry l.domain_id with
      | Some Retired -> `Retired
      | Some (Running existing) -> `Existing existing
      | Some (Waiting jobs) ->
          (* The inbox is new, so not closed. *)
          List.iter (fun job -> Inbox.push l.inbox (Job job)) (List.rev jobs);
          Hashtbl.replace registry l.domain_id (Running l);
          `Registered true
      | None ->
          Hashtbl.replace registry l.domain_id (Running l);
          `Registered false)
  in
  match outcome with
  | `Registered had_work ->
      if had_work then wake_up l;
      `Ok
  | (`Existing _ | `Retired) as err -> err

let retire domain_id =
  with_registry (fun () -> Hashtbl.replace registry domain_id Retired)

(* Posts [job] to the loop of domain [domain_id], or keeps it until that loop
   starts.
   @raise Loop_retired if that loop is retired. *)
let post_to_domain domain_id job =
  match
    with_registry (fun () ->
      match Hashtbl.find_opt registry domain_id with
      | Some (Running l) -> `Post l
      | Some Retired -> `Retired
      | Some (Waiting jobs) ->
          Hashtbl.replace registry domain_id (Waiting (job :: jobs));
          `Kept
      | None ->
          Hashtbl.replace registry domain_id (Waiting [job]);
          `Kept)
  with
  | `Post l -> post l job
  | `Retired -> raise Loop_retired
  | `Kept -> ()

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
   promises are told, the domain is marked retired in the registry, and the
   notification is removed. *)
let retire_loop l =
  Atomic.set l.retired true;
  Inbox.close l.inbox;
  abandon_all l.inbox;
  give_up_followed l;
  retire l.domain_id;
  Lwt_unix.stop_notification l.notification

(* The loop of the main domain, once made: [Lwt_unix.fork] runs with a single
   domain, so this is the only loop a child of a fork can have. *)
let main_loop : loop option Atomic.t = Atomic.make None

let domain_loop : loop Lwt_dls.t =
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
    match register l with
    | `Ok ->
        (Lwt_unix.at_loop_exit [@alert "-trespassing"]) (fun () ->
          retire_loop l);
        if Lwt_dls.is_main_domain () then Atomic.set main_loop (Some l);
        l
    | `Existing existing ->
        Lwt_unix.stop_notification notification;
        existing
    | `Retired ->
        Lwt_unix.stop_notification notification;
        raise Loop_retired)

let self () =
  let l = Lwt_dls.get domain_loop in
  if Atomic.get l.retired then raise Loop_retired;
  l

(* Every loop of a program that links this module registers when it starts, so
   that [adopt] needs no setup. Programs that do not link it pay nothing. *)
let () =
  (Lwt_main.on_loop_start [@alert "-trespassing"]) (fun () ->
    (* A loop run after the retirement, by a [Domain.at_exit] callback, still
       runs. It just cannot be reached from other domains. *)
    try ignore (self ()) with Loop_retired -> ())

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
   | A value several loops can wait for                              |
   +-----------------------------------------------------------------+ *)

(* The invariant of this module: a waiter's promise is only used on its own
   domain. It is stored as data, and resolved by work posted to its loop. A
   critical section does a bounded amount of work, except reversing a list or
   compacting a queue of waiters. It performs no Lwt operation and no system
   call. *)

type 'a waiter =
  { w_loop : loop
  ; w_thread : int
    (* The system thread that created the waiter. Another thread of the same
       domain must post to the loop even if no loop is running yet, since the
       creator may be about to enter [Lwt_main.run]. *)
  ; w_promise : 'a Lwt.t
  ; w_resolver : 'a Lwt.u
  ; mutable w_withdrawn : bool
    (* Set when the waiter's promise is canceled; see [waiters] below. *)
  ; mutable w_epoch : int
    (* The epoch of the queue when the waiter entered it, or -1 before that
       and once it is served; see [waiters] below. Under the queue's lock, like
       the flag. *)
  ; w_state : int Atomic.t
    (* Who has the waiter: see [wake_with]. One of the four constants
       below. *)
  ; mutable w_give_back : unit -> unit
    (* How to hand back what the waiter was served, should it be canceled before
       it takes it. Written by the server before it marks the waiter served, so
       whoever sees it served sees this too. *)
  }

let waiting = 0
let canceled = 1
let served = 2
let settled = 3
let no_give_back () = ()

(* Always built outside the lock: making a promise is an Lwt operation, and
   [self ()] may create the handle of the loop, which makes a notification and
   takes the lock of the registry.
   @raise Loop_retired if the loop of the calling domain is retired: nobody
   could wake the waiter. *)
let new_waiter () =
  let w_loop = self () in
  let promise, resolver = Lwt.task () in
  { w_loop
  ; w_thread = Thread.id (Thread.self ())
  ; w_promise = promise
  ; w_resolver = resolver
  ; w_withdrawn = false
  ; w_epoch = -1
  ; w_state = Atomic.make waiting
  ; w_give_back = no_give_back }

(* Runs [attempt] with a new waiter, or rejects if the calling loop is
   retired. *)
let with_new_waiter attempt =
  match new_waiter () with
  | w -> attempt (Some w)
  | exception (Loop_retired as exn) -> Lwt.fail exn

(* Serving a waiter, and the race with its cancellation. The server chooses [w]
   under the lock and wakes it outside, and [w]'s domain may cancel it at any
   point. Compare-and-set on [w_state] decides who has the resource, as in Eio:

   - the server moves [w] from [waiting] to [served]; if [w] was canceled
     first, the server hands the resource on ([on_dead]);
   - the cancellation moves [w] from [waiting] to [canceled]; if [w] was
     served, it moves it to [settled] and gives the resource back
     ([w_give_back]);
   - the posted wake-up, the retirement of its loop and a refused post move
     [w] from [served] to [settled], and only the one that does it delivers or
     gives back. The wake-up gives back too if the promise is no longer
     pending: [Lwt.cancel] rejects all the promises it reaches before it runs
     their callbacks, so the release of a holder canceled with [w] can serve
     [w] before the cancellation of [w] runs.

   Unlike in Eio, a canceled waiter does not keep what it was served: its
   promise is rejected, so nobody would release it. [on_dead] runs wherever the
   race is decided, so it must work from any domain. *)
let wake_with w ~resolve ~on_dead =
  w.w_give_back <- on_dead;
  if not (Atomic.compare_and_set w.w_state waiting served)
  then on_dead ()
  else begin
    let deliver () =
      if Atomic.compare_and_set w.w_state served settled
      then
        if Lwt.is_sleeping w.w_promise then resolve w.w_resolver else on_dead ()
    and give_back () =
      if Atomic.compare_and_set w.w_state served settled then on_dead ()
    in
    (* Resolved at once only on the waiter's loop, by the thread that created
       it (and only if no other thread is currently running the loop). Another
       thread of the domain posts to the loop, which wakes it even if
       [Lwt_main.run] starts concurrently. *)
    if
      (not (Atomic.get w.w_loop.retired))
      && w.w_loop.domain_id = (Domain.self () :> int)
      && w.w_thread = Thread.id (Thread.self ())
      && (Lwt_main.running_on_same_thread_as_loop [@alert "-trespassing"]) ()
    then deliver ()
    else
      (* If the loop is retired before the wake-up runs, the resource had been
         handed to a waiter that will never take it, and goes back. A waiter of
         a loop already retired goes this way too, even on its own domain,
         where no loop runs any more: the post fails. *)
      try post w.w_loop {run = deliver; abandon = give_back}
      with Loop_retired -> give_back ()
  end

let wake w v ~on_dead =
  wake_with w ~resolve:(fun r -> Lwt.wakeup_later r v) ~on_dead

(* The other half of the race, run by the waiter's promise when it is canceled,
   on its own domain. [withdraw] takes [w] out of its queue, under the lock. *)
let cancel_waiter w ~withdraw =
  if Atomic.compare_and_set w.w_state waiting canceled
  then withdraw ()
  else if Atomic.compare_and_set w.w_state served settled
  then w.w_give_back ()

let on_cancel_withdraw w ~withdraw =
  Lwt.on_cancel w.w_promise (fun () -> cancel_waiter w ~withdraw)

(* Applies [f] to each element, even if it raises for one of them. The first
   exception is raised again at the end. For the loops that wake several
   waiters, already taken out of their queue: one left out would never be
   woken. *)
let iter_all f l =
  let failure = ref None in
  List.iter
    (fun x ->
       try f x
       with exn ->
         if Option.is_none !failure
         then failure := Some (exn, Printexc.get_raw_backtrace ()))
    l;
  Option.iter (fun (exn, bt) -> Printexc.raise_with_backtrace exn bt) !failure

(* A first-in, first-out queue kept as a pair of lists. *)
type 'a queue = {mutable front : 'a list; mutable back : 'a list}

let queue_create () = {front = []; back = []}
let queue_push q x = q.back <- x :: q.back
let queue_push_front q x = q.front <- x :: q.front

let rec queue_pop q =
  match q.front with
  | x :: rest ->
      q.front <- rest;
      Some x
  | [] -> (
    match q.back with
    | [] -> None
    | back ->
        q.front <- List.rev back;
        q.back <- [];
        queue_pop q)

(* Empties the queue in constant time, handing the two lists to the caller, who
   assembles them outside the lock. *)
let queue_take_all q =
  let front = q.front and back = q.back in
  q.front <- [];
  q.back <- [];
  front, back

let queue_assemble (front, back) = front @ List.rev back

(* Removes [x], found by physical equality, if it is in the queue. Linear. *)
let queue_remove q x =
  let rec remove acc = function
    | [] -> None
    | y :: rest ->
        if y == x
        then Some (List.rev_append acc rest)
        else remove (y :: acc) rest
  in
  match remove [] q.front with
  | Some front ->
      q.front <- front;
      true
  | None -> (
    match remove [] q.back with
    | Some back ->
        q.back <- back;
        true
    | None -> false)

(* A queue of waiters with lazy cancellation: a canceled waiter is only
   marked, so that withdrawing is O(1), and it is skipped when the queue is
   emptied or served. Marked waiters are compacted away once they outnumber the
   live ones.

   A waiter canceled after it left the queue, served alone or taken with all
   the others, must leave the counts alone. So each waiter records the [epoch]
   of the queue it entered, taking them all starts a new epoch, and serving a
   waiter marks it: a waiter is in the queue when the two agree. *)
type 'a waiters =
  { wq : 'a waiter queue
  ; mutable live : int
  ; mutable withdrawn : int
  ; mutable epoch : int }

let waiters_create () =
  {wq = queue_create (); live = 0; withdrawn = 0; epoch = 0}

let waiters_push ws w =
  w.w_epoch <- ws.epoch;
  queue_push ws.wq w;
  ws.live <- ws.live + 1

let rec waiters_pop ws =
  match queue_pop ws.wq with
  | None -> None
  | Some w when w.w_withdrawn ->
      ws.withdrawn <- ws.withdrawn - 1;
      waiters_pop ws
  | Some w ->
      w.w_epoch <- -1;
      ws.live <- ws.live - 1;
      Some w

let waiters_withdraw ws w =
  if w.w_epoch = ws.epoch && not w.w_withdrawn
  then begin
    w.w_withdrawn <- true;
    ws.live <- ws.live - 1;
    ws.withdrawn <- ws.withdrawn + 1;
    if ws.withdrawn > 8 && ws.withdrawn > ws.live
    then begin
      let live = List.filter (fun w -> not w.w_withdrawn) in
      ws.wq.front <- live ws.wq.front;
      ws.wq.back <- live ws.wq.back;
      ws.withdrawn <- 0
    end
  end

(* Empties the queue in constant time; the withdrawn waiters are dropped by
   [waiters_assemble], outside the lock, which is safe because nothing writes
   their flag once the epoch has moved on. *)
let waiters_take_all ws =
  let taken = queue_take_all ws.wq in
  ws.live <- 0;
  ws.withdrawn <- 0;
  ws.epoch <- ws.epoch + 1;
  taken

let waiters_assemble taken =
  List.filter (fun w -> not w.w_withdrawn) (queue_assemble taken)

module Ivar = struct
  type 'a state = Pending | Fulfilled of 'a | Rejected of exn
  type 'a t = {mutex : Mutex.t; mutable state : 'a state; waiters : 'a waiters}

  let create () =
    {mutex = Mutex.create (); state = Pending; waiters = waiters_create ()}

  let of_value v =
    {mutex = Mutex.create (); state = Fulfilled v; waiters = waiters_create ()}

  let is_pending t =
    Mutex.lock t.mutex;
    let pending = match t.state with Pending -> true | _ -> false in
    Mutex.unlock t.mutex; pending

  let peek t =
    Mutex.lock t.mutex;
    let outcome =
      match t.state with
      | Pending -> None
      | Fulfilled v -> Some (Ok v)
      | Rejected e -> Some (Error e)
    in
    Mutex.unlock t.mutex; outcome

  let wake_all waiters result =
    (* A waiter of this loop is resolved on this loop with [Lwt.wakeup_later].
       A waiter whose loop has gone is skipped. *)
    let resolve r =
      match result with
      | Ok v -> Lwt.wakeup_later r v
      | Error e -> Lwt.wakeup_later_exn r e
    in
    iter_all (fun w -> wake_with w ~resolve ~on_dead:no_give_back) waiters

  (* Settles [t], or reports that it was settled already. Returns the waiters to
     wake, so that the waking is done by the caller, outside the lock. *)
  let settle t state =
    Mutex.lock t.mutex;
    match t.state with
    | Pending ->
        t.state <- state;
        let taken = waiters_take_all t.waiters in
        Mutex.unlock t.mutex;
        Some (waiters_assemble taken)
    | Fulfilled _ | Rejected _ -> Mutex.unlock t.mutex; None

  let try_resolve t v =
    match settle t (Fulfilled v) with
    | Some waiters -> wake_all waiters (Ok v); true
    | None -> false

  let try_reject t e =
    match settle t (Rejected e) with
    | Some waiters -> wake_all waiters (Error e); true
    | None -> false

  let resolve t v =
    if not (try_resolve t v) then invalid_arg "Lwt_multicore.Ivar.resolve"

  let reject t e =
    if not (try_reject t e) then invalid_arg "Lwt_multicore.Ivar.reject"

  let withdraw t w =
    Mutex.lock t.mutex;
    waiters_withdraw t.waiters w;
    Mutex.unlock t.mutex

  let await t =
    (* A settled value is answered at once, with nothing allocated beyond the
       promise; a waiter is made only for a pending one. *)
    let rec attempt waiter =
      Mutex.lock t.mutex;
      match t.state, waiter with
      | Fulfilled v, _ -> Mutex.unlock t.mutex; Lwt.return v
      | Rejected e, _ -> Mutex.unlock t.mutex; Lwt.fail e
      | Pending, None -> Mutex.unlock t.mutex; with_new_waiter attempt
      | Pending, Some w ->
          waiters_push t.waiters w;
          Mutex.unlock t.mutex;
          (* Canceling the local promise withdraws this loop's interest and
             leaves [t] and the other waiters alone. *)
          on_cancel_withdraw w ~withdraw:(fun () -> withdraw t w);
          w.w_promise
    in
    attempt None
end

(* Waits until a domain's loop has finished (announced through [done_]), then
   joins its domain from a system thread so that the calling loop keeps running
   and [Lwt_preemptive] threads are not held while the domain is still busy.
   If canceled while waiting, fails without joining: a later call joins it.

   Called on the domain that it waits for, by a loop or a service that stops
   itself, it does not join: [done_] is resolved there once the loop has ended,
   and a thread of that domain that joined it would keep it from terminating.
   A later call from another domain joins it. *)
let await_and_join done_ domain =
  let join () =
    if Domain.get_id domain = Domain.self ()
    then Lwt.return_unit
    else Lwt_preemptive.detach Domain.join domain
  in
  Lwt.try_bind
    (fun () -> Ivar.await done_)
    join
    (fun exn ->
       if Ivar.is_pending done_
       then Lwt.fail exn
       else Lwt.bind (join ()) (fun () -> Lwt.fail exn))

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

let adopt (p : 'a Lwt.t) : 'a Lwt.t =
  match Private.promise_owner_domain p with
  (* Already resolved, so owned by nobody and readable from anywhere. *)
  | None -> p
  | Some owner ->
      if owner = Lwt_dls.self_token ()
      then
        (* Already ours: adopting it would only add a round trip, so it is
           returned unchanged. *)
        p
      else
        (* Canceling leaves [p] alone, since it is not ours: its callback stays
           on it until it is resolved, as with any [on_any]. *)
        follow ~send:(post_to_domain (owner :> int)) ~cancel:false (fun () -> p)

let call loop f =
  follow ~send:(post loop) ~cancel:true (fun () -> Lwt.apply f ())

(* [Loop.post] hides it below. *)
let post_job = post

module Loop = struct
  type t = loop
  type spawned = {loop : loop; stop_loop : unit -> unit Lwt.t}

  let self = self
  let equal a b = a.domain_id = b.domain_id
  let is_current l = l.domain_id = (Domain.self () :> int)
  let is_retired l = Atomic.get l.retired
  let handle s = s.loop
  let post = post_work

  let try_post loop f =
    match post_work loop f with () -> true | exception Loop_retired -> false

  let call = call

  (* The new domain makes its loop and hands it over, then runs it until
     [stop]. The caller waits on a condition variable for the handle. *)
  let spawn () =
    let mu = Stdlib.Mutex.create () in
    let cv = Stdlib.Condition.create () in
    let ready = ref None in
    let publish outcome =
      Stdlib.Mutex.lock mu;
      ready := Some outcome;
      Stdlib.Condition.signal cv;
      Stdlib.Mutex.unlock mu
    in
    let done_ = Ivar.create () in
    let domain =
      Domain.spawn (fun () ->
        match
          let stopped, stop = Lwt.wait () in
          self (), stopped, stop
        with
        | exception exn -> publish (Error exn)
        | l, stopped, stop -> (
            publish (Ok (l, stopped, stop));
            (* Reported through [done_], not raised out of the domain, so that
               the thread that joins it does not die of it and [Lwt_preemptive]
               is only used once the loop has ended. *)
            match Lwt_main.run stopped with
            | () -> Ivar.resolve done_ ()
            | exception exn -> Ivar.reject done_ exn))
    in
    Stdlib.Mutex.lock mu;
    let rec wait () =
      match !ready with
      | Some outcome -> Stdlib.Mutex.unlock mu; outcome
      | None ->
          Stdlib.Condition.wait cv mu;
          wait ()
    in
    match wait () with
    | Error exn -> Domain.join domain; raise exn
    | Ok (l, stopped, stop) ->
        let stop_loop () =
          (try
             post_job l
               { run =
                   (fun () ->
                     if Lwt.is_sleeping stopped then Lwt.wakeup_later stop ())
               ; abandon = ignore }
           with Loop_retired -> ());
          await_and_join done_ domain
        in
        {loop = l; stop_loop}

  (* The request goes through the inbox, after the work posted before it. The
     domain is joined from a system thread once its loop ends, so that this
     loop keeps running meanwhile. *)
  let stop s = s.stop_loop ()

  let with_loop f =
    let s = spawn () in
    Lwt.finalize (fun () -> f (handle s)) (fun () -> Lwt.no_cancel (stop s))
end

(* +-----------------------------------------------------------------+
   | Mutual exclusion, conditions, counting                          |
   +-----------------------------------------------------------------+ *)

(* The three below keep their state under an ordinary mutex, and their waiters
   in a queue. A served waiter that turns out to be canceled hands the
   resource back through the release path (see [wake]). Each hand-back
   consumes one waiter, so the chain of hand-backs terminates. *)

module Mutex = struct
  type t = {guard : Stdlib.Mutex.t; mutable held : bool; waiters : unit waiters}

  let create () =
    {guard = Stdlib.Mutex.create (); held = false; waiters = waiters_create ()}

  let is_locked t =
    Stdlib.Mutex.lock t.guard;
    let held = t.held in
    Stdlib.Mutex.unlock t.guard;
    held

  let is_empty t =
    Stdlib.Mutex.lock t.guard;
    let empty = t.waiters.live = 0 in
    Stdlib.Mutex.unlock t.guard;
    empty

  let try_lock t =
    Stdlib.Mutex.lock t.guard;
    let free = not t.held in
    if free then t.held <- true;
    Stdlib.Mutex.unlock t.guard;
    free

  (* Hands the lock to the next live waiter, or releases it. Also the path taken
     when a served waiter turns out to have been canceled. *)
  let rec hand_over t =
    Stdlib.Mutex.lock t.guard;
    match waiters_pop t.waiters with
    | None ->
        t.held <- false;
        Stdlib.Mutex.unlock t.guard
    | Some w ->
        (* The lock stays held and passes to [w] without becoming free, so that
           no third party can jump the queue. *)
        Stdlib.Mutex.unlock t.guard;
        wake w () ~on_dead:(fun () -> hand_over t)

  let unlock t =
    Stdlib.Mutex.lock t.guard;
    if not t.held
    then Stdlib.Mutex.unlock t.guard
    else begin
      Stdlib.Mutex.unlock t.guard;
      hand_over t
    end

  (* The fast path allocates nothing. A waiter is made only when needed,
     outside the lock, and the test is made again with it in hand. The other
     waits of this module have the same shape. *)
  let lock t =
    let rec attempt waiter =
      Stdlib.Mutex.lock t.guard;
      if not t.held
      then begin
        t.held <- true;
        Stdlib.Mutex.unlock t.guard;
        Lwt.return_unit
      end
      else
        match waiter with
        | None ->
            Stdlib.Mutex.unlock t.guard;
            with_new_waiter attempt
        | Some w ->
            waiters_push t.waiters w;
            Stdlib.Mutex.unlock t.guard;
            on_cancel_withdraw w ~withdraw:(fun () ->
              Stdlib.Mutex.lock t.guard;
              waiters_withdraw t.waiters w;
              Stdlib.Mutex.unlock t.guard);
            w.w_promise
    in
    attempt None

  let with_lock t f =
    Lwt.bind (lock t) (fun () ->
      Lwt.finalize f (fun () -> unlock t; Lwt.return_unit))
end

module Semaphore = struct
  type t = {guard : Stdlib.Mutex.t; mutable count : int; waiters : unit waiters}

  let create count =
    if count < 0 then invalid_arg "Lwt_multicore.Semaphore.create";
    {guard = Stdlib.Mutex.create (); count; waiters = waiters_create ()}

  let available t =
    Stdlib.Mutex.lock t.guard;
    let count = t.count in
    Stdlib.Mutex.unlock t.guard;
    count

  let try_acquire t =
    Stdlib.Mutex.lock t.guard;
    let available = t.count > 0 in
    if available then t.count <- t.count - 1;
    Stdlib.Mutex.unlock t.guard;
    available

  (* Gives the unit to the next live waiter, or puts it back in the count. *)
  let rec release t =
    Stdlib.Mutex.lock t.guard;
    match waiters_pop t.waiters with
    | None ->
        t.count <- t.count + 1;
        Stdlib.Mutex.unlock t.guard
    | Some w ->
        Stdlib.Mutex.unlock t.guard;
        wake w () ~on_dead:(fun () -> release t)

  let acquire t =
    let rec attempt waiter =
      Stdlib.Mutex.lock t.guard;
      if t.count > 0
      then begin
        t.count <- t.count - 1;
        Stdlib.Mutex.unlock t.guard;
        Lwt.return_unit
      end
      else
        match waiter with
        | None ->
            Stdlib.Mutex.unlock t.guard;
            with_new_waiter attempt
        | Some w ->
            waiters_push t.waiters w;
            Stdlib.Mutex.unlock t.guard;
            on_cancel_withdraw w ~withdraw:(fun () ->
              Stdlib.Mutex.lock t.guard;
              waiters_withdraw t.waiters w;
              Stdlib.Mutex.unlock t.guard);
            w.w_promise
    in
    attempt None

  let with_acquire t f =
    Lwt.bind (acquire t) (fun () ->
      Lwt.finalize f (fun () -> release t; Lwt.return_unit))
end

module Condition = struct
  type 'a t = {guard : Stdlib.Mutex.t; waiters : 'a waiters}

  let create () = {guard = Stdlib.Mutex.create (); waiters = waiters_create ()}

  (* A signal holds no resource: with no live waiter, the value is dropped,
     as in [Lwt_condition]. *)
  let rec signal t v =
    Stdlib.Mutex.lock t.guard;
    let w = waiters_pop t.waiters in
    Stdlib.Mutex.unlock t.guard;
    match w with
    | None -> ()
    | Some w -> wake w v ~on_dead:(fun () -> signal t v)

  let broadcast t v =
    Stdlib.Mutex.lock t.guard;
    let taken = waiters_take_all t.waiters in
    Stdlib.Mutex.unlock t.guard;
    iter_all (fun w -> wake w v ~on_dead:no_give_back) (waiters_assemble taken)

  let broadcast_exn t exn =
    Stdlib.Mutex.lock t.guard;
    let taken = waiters_take_all t.waiters in
    Stdlib.Mutex.unlock t.guard;
    iter_all
      (fun w ->
         wake_with w
           ~resolve:(fun r -> Lwt.wakeup_later_exn r exn)
           ~on_dead:no_give_back)
      (waiters_assemble taken)

  let wait ~mutex t =
    match new_waiter () with
    | exception (Loop_retired as exn) -> Lwt.fail exn
    | w ->
        Stdlib.Mutex.lock t.guard;
        waiters_push t.waiters w;
        Stdlib.Mutex.unlock t.guard;
        on_cancel_withdraw w ~withdraw:(fun () ->
          Stdlib.Mutex.lock t.guard;
          waiters_withdraw t.waiters w;
          Stdlib.Mutex.unlock t.guard);
        (* Release the mutex while waiting, and take it again afterwards, so
           that a signaling loop can get in. *)
        Mutex.unlock mutex;
        Lwt.finalize
          (fun () -> w.w_promise)
          (fun () -> Lwt.no_cancel (Mutex.lock mutex))
end

module Channel = struct
  exception Closed

  type 'a t =
    { guard : Stdlib.Mutex.t
    ; capacity : int
    ; items : 'a queue
    ; takers : 'a option waiters
      (* Loops waiting to take. Each gets an option, [None] meaning that the
         channel is closed and drained, so that a consumer sees the end
         instead of waiting forever. *)
    ; room : unit waiters
      (* Loops waiting for room. They carry no value. A woken pusher holds a
         reservation, and retries. *)
    ; mutable size : int
      (* Kept, so that a push does not walk the lists under the lock. *)
    ; mutable reserved : int
      (* Room reserved for woken pushers that have not retried yet: a newcomer
         counts it as taken, so a waiting pusher cannot be overtaken. A
         canceled pusher gives its reservation back. *)
    ; mutable closed : bool
    ; mutable orphan : ('a -> unit) option
      (* Set by [kill], for a service whose loop died: what to do with an item
         given back to the channel, which nobody will take. *)
    }

  let create ~capacity =
    if capacity < 0 then invalid_arg "Lwt_multicore.Channel.create";
    { guard = Stdlib.Mutex.create ()
    ; capacity
    ; items = queue_create ()
    ; takers = waiters_create ()
    ; room = waiters_create ()
    ; size = 0
    ; reserved = 0
    ; closed = false
    ; orphan = None }

  let length t =
    Stdlib.Mutex.lock t.guard;
    let n = t.size in
    Stdlib.Mutex.unlock t.guard;
    n

  let is_closed t =
    Stdlib.Mutex.lock t.guard;
    let closed = t.closed in
    Stdlib.Mutex.unlock t.guard;
    closed

  (* Hands [v] to a waiting taker, or stores it. Also the path of a value given
     back by a canceled taker, which goes to the front, so that order is
     kept. *)
  let rec deposit t v =
    Stdlib.Mutex.lock t.guard;
    match waiters_pop t.takers with
    | Some w ->
        Stdlib.Mutex.unlock t.guard;
        wake w (Some v) ~on_dead:(fun () -> deposit t v)
    | None -> (
      match t.orphan with
      | Some orphan ->
          Stdlib.Mutex.unlock t.guard;
          orphan v
      | None ->
          queue_push_front t.items v;
          t.size <- t.size + 1;
          Stdlib.Mutex.unlock t.guard)

  (* Room may have appeared: reserves it for the first waiting pusher, if the
     room is real (a value given back can hold the channel over its bound).
     For a rendezvous channel ([capacity = 0]), a waiting pusher is woken when
     no buffered item is waiting and there are more waiting takers than
     reserved pushers. Called in the critical section that freed the room or
     added a taker. *)
  let reserve_locked t =
    let can_reserve =
      if t.capacity = 0
      then t.size = 0 && t.reserved < t.takers.live
      else t.size + t.reserved < t.capacity
    in
    if not can_reserve
    then None
    else
      match waiters_pop t.room with
      | None -> None
      | Some w ->
          t.reserved <- t.reserved + 1;
          Some w

  (* A taker to hand an item to at once. In a rendezvous channel, the first
     [reserved] takers are kept for the pushers woken for them, so that a
     newcomer does not overtake a pusher whose loop has not retried yet. *)
  let free_taker_locked t =
    if t.capacity = 0 && t.reserved >= t.takers.live
    then None
    else waiters_pop t.takers

  let rec wake_reserved t = function
    | None -> ()
    | Some w -> wake w () ~on_dead:(fun () -> release_reservation t)

  (* A reservation that will not be used, by a pusher canceled after it was
     served: the slot goes to the next pusher, or is free. *)
  and release_reservation t =
    Stdlib.Mutex.lock t.guard;
    t.reserved <- t.reserved - 1;
    let next = reserve_locked t in
    Stdlib.Mutex.unlock t.guard;
    wake_reserved t next

  (* The retry of a woken pusher, which holds a reservation. *)
  let rec push_reserved t v =
    Stdlib.Mutex.lock t.guard;
    t.reserved <- t.reserved - 1;
    if t.closed
    then begin
      Stdlib.Mutex.unlock t.guard;
      Lwt.fail Closed
    end
    else
      match waiters_pop t.takers with
      | Some taker ->
          (* Straight to a consumer that came meanwhile; the reserved slot is
             then unused, and goes to the next pusher. *)
          let next = reserve_locked t in
          Stdlib.Mutex.unlock t.guard;
          iter_all
            (fun f -> f ())
            [ (fun () -> wake taker (Some v) ~on_dead:(fun () -> deposit t v))
            ; (fun () -> wake_reserved t next) ];
          Lwt.return_unit
      | None ->
          if t.capacity = 0
          then begin
            (* The taker that woke us was canceled meanwhile: wait again. *)
            Stdlib.Mutex.unlock t.guard;
            push t v
          end
          else begin
            queue_push t.items v;
            t.size <- t.size + 1;
            Stdlib.Mutex.unlock t.guard;
            Lwt.return_unit
          end

  and push t v =
    let rec attempt waiter =
      Stdlib.Mutex.lock t.guard;
      if t.closed
      then begin
        Stdlib.Mutex.unlock t.guard;
        Lwt.fail Closed
      end
      else
        match free_taker_locked t with
        | Some taker ->
            (* Straight to a waiting consumer, without touching the buffer. *)
            Stdlib.Mutex.unlock t.guard;
            wake taker (Some v) ~on_dead:(fun () -> deposit t v);
            Lwt.return_unit
        | None -> (
            if t.size + t.reserved < t.capacity
            then begin
              queue_push t.items v;
              t.size <- t.size + 1;
              Stdlib.Mutex.unlock t.guard;
              Lwt.return_unit
            end
            else
              (* Full, reservations included: wait for room, which will be
                 reserved for us, and retry then. The value stays with us, so
                 canceling a push is harmless. *)
              match waiter with
              | None ->
                  Stdlib.Mutex.unlock t.guard;
                  with_new_waiter attempt
              | Some w ->
                  waiters_push t.room w;
                  Stdlib.Mutex.unlock t.guard;
                  on_cancel_withdraw w ~withdraw:(fun () ->
                    Stdlib.Mutex.lock t.guard;
                    waiters_withdraw t.room w;
                    Stdlib.Mutex.unlock t.guard);
                  Lwt.bind w.w_promise (fun () -> push_reserved t v))
    in
    attempt None

  let take t =
    let rec attempt waiter =
      Stdlib.Mutex.lock t.guard;
      match queue_pop t.items with
      | Some v ->
          t.size <- t.size - 1;
          (* Taking freed a slot, so a blocked producer may go. *)
          let next = reserve_locked t in
          Stdlib.Mutex.unlock t.guard;
          wake_reserved t next;
          Lwt.return (Some v)
      | None -> (
          if t.closed
          then begin
            Stdlib.Mutex.unlock t.guard;
            Lwt.return_none
          end
          else
            match waiter with
            | None ->
                Stdlib.Mutex.unlock t.guard;
                with_new_waiter attempt
            | Some w ->
                waiters_push t.takers w;
                let next = if t.capacity = 0 then reserve_locked t else None in
                Stdlib.Mutex.unlock t.guard;
                on_cancel_withdraw w ~withdraw:(fun () ->
                  Stdlib.Mutex.lock t.guard;
                  waiters_withdraw t.takers w;
                  Stdlib.Mutex.unlock t.guard);
                wake_reserved t next;
                w.w_promise)
    in
    attempt None

  let try_push t v =
    Stdlib.Mutex.lock t.guard;
    if t.closed
    then begin
      Stdlib.Mutex.unlock t.guard;
      `Closed
    end
    else
      match free_taker_locked t with
      | Some taker ->
          Stdlib.Mutex.unlock t.guard;
          wake taker (Some v) ~on_dead:(fun () -> deposit t v);
          `Ok
      | None ->
          if t.size + t.reserved < t.capacity
          then begin
            queue_push t.items v;
            t.size <- t.size + 1;
            Stdlib.Mutex.unlock t.guard;
            `Ok
          end
          else begin
            Stdlib.Mutex.unlock t.guard;
            `Full
          end

  let try_take t =
    Stdlib.Mutex.lock t.guard;
    match queue_pop t.items with
    | Some v ->
        t.size <- t.size - 1;
        let next = reserve_locked t in
        Stdlib.Mutex.unlock t.guard;
        wake_reserved t next;
        `Item v
    | None ->
        let closed = t.closed in
        Stdlib.Mutex.unlock t.guard;
        if closed then `Closed else `Empty

  (* Closes the channel, under the lock. Returns the waiters to wake, outside
     it. *)
  let close_locked t =
    if t.closed
    then ([], []), ([], [])
    else begin
      t.closed <- true;
      waiters_take_all t.takers, waiters_take_all t.room
    end

  (* Consumers get the end of the channel, and producers waiting for room are
     rejected, since pushing to a closed channel fails. *)
  let wake_closed (takers, room) =
    iter_all
      (fun f -> f ())
      [ (fun () ->
          iter_all
            (fun w -> wake w None ~on_dead:no_give_back)
            (waiters_assemble takers))
      ; (fun () ->
          iter_all
            (fun w ->
               wake_with w
                 ~resolve:(fun r -> Lwt.wakeup_later_exn r Closed)
                 ~on_dead:no_give_back)
            (waiters_assemble room)) ]

  let close t =
    Stdlib.Mutex.lock t.guard;
    let taken = close_locked t in
    Stdlib.Mutex.unlock t.guard;
    wake_closed taken

  (* For a service whose loop died: closes the channel, and hands the items it
     holds, and those given back to it later, to [orphan]. All under one lock,
     so that no item is stored after it. *)
  let kill t orphan =
    Stdlib.Mutex.lock t.guard;
    t.orphan <- Some orphan;
    let items = queue_take_all t.items in
    t.size <- 0;
    let taken = close_locked t in
    Stdlib.Mutex.unlock t.guard;
    iter_all
      (fun f -> f ())
      [ (fun () -> wake_closed taken)
      ; (fun () -> iter_all orphan (queue_assemble items)) ]
end

(* +-----------------------------------------------------------------+
   | A domain that serves requests                                   |
   +-----------------------------------------------------------------+ *)

exception Stopped

(* A rejection with [Channel.Closed], when sending to the channel of a service,
   means that it was stopped, or that it died: the call did not run.
   The exception of a death goes only to the calls that were running, and to
   [stop]. *)
let handle_closed p =
  Lwt.catch
    (fun () -> p)
    (function Channel.Closed -> Lwt.fail Stopped | exn -> Lwt.fail exn)

module Service = struct
  type ('req, 'res) request =
    {req : 'req; reply : 'res Ivar.t; canceled : bool Atomic.t}

  type ('req, 'res) t =
    { requests : ('req, 'res) request Channel.t
    ; stopped : unit Ivar.t
    ; domain : unit Domain.t }

  let create ?(capacity = 64) ?(max_concurrency = 1) ?dispose ~init handler =
    if capacity < 1 || max_concurrency < 1
    then invalid_arg "Lwt_multicore.Service.create";
    let requests = Channel.create ~capacity in
    let stopped = Ivar.create () in
    let death = Atomic.make None in
    let domain =
      Domain.spawn (fun () ->
        (* Set once [serve] finishes draining the channel normally, before
           [dispose] runs. A failure of [dispose] fails [stop] without
           masking [Stopped] on later calls. *)
        let drained = ref false in
        (* Replies of the requests currently being served. They are no longer
           in the queue, so they are kept here for a death of the service to
           reject them. Touched only on this service's domain. *)
        let in_flight : (int, 'res Ivar.t) Hashtbl.t =
          Hashtbl.create max_concurrency
        in
        let next_id = ref 0 in
        let serve handle =
          let rec worker () =
            Lwt.bind (Channel.take requests) (function
              | None -> Lwt.return_unit
              | Some r when Option.is_some (Atomic.get death) ->
                  (* Taken by a loop run after the death, by an exit hook. It
                     did not run. *)
                  ignore (Ivar.try_reject r.reply Stopped);
                  Lwt.return_unit
              | Some r when Atomic.get r.canceled ->
                  (* Canceled while still queued: skip running the handler. *)
                  worker ()
              | Some r ->
                  let id = !next_id in
                  incr next_id;
                  Hashtbl.replace in_flight id r.reply;
                  (* The reply may already be rejected, if the service died
                     meanwhile. *)
                  Lwt.bind
                    (Lwt.catch
                       (fun () ->
                          Lwt.bind (handle r.req) (fun res ->
                            ignore (Ivar.try_resolve r.reply res);
                            Lwt.return_unit))
                       (fun exn ->
                          ignore (Ivar.try_reject r.reply exn);
                          Lwt.return_unit))
                    (fun () ->
                       Hashtbl.remove in_flight id;
                       worker ()))
          in
          Lwt.bind
            (if max_concurrency = 1
             then worker ()
             else Lwt.join (List.init max_concurrency (fun _ -> worker ())))
            (fun () ->
               drained := true;
               Lwt.return_unit)
        in
        let run_service () =
          Lwt.bind (Lwt.apply init ()) (fun state ->
            let run_dispose () =
              match dispose with
              | Some f when Option.is_none (Atomic.get death) ->
                  Lwt.apply f state
              | Some _ | None ->
                  (* Not after a death: a loop run later on this domain, by
                     an exit hook, can still end [serve], but the state is
                     that of a dead service. *)
                  Lwt.return_unit
            in
            Lwt.bind
              (Lwt.catch
                 (fun () -> serve (handler state))
                 (fun exn -> Lwt.bind (run_dispose ()) (fun () -> Lwt.fail exn)))
              run_dispose)
        in
        (* [init] runs here, on the domain of the service, so that the
           resources it makes belong to this loop. *)
        match Lwt_main.run (run_service ()) with
        | () ->
            (* Announced before this domain exits, so that [stop] can wait
               for the work to be finished rather than for the domain to be
               reaped. *)
            Ivar.resolve stopped ()
        | exception exn ->
            (* The loop died, of an exception it does not catch, or [init] or
               [dispose] failed. Every call is rejected. The ones being served
               get the exception. The ones that did not run get [Stopped]: the
               ones in the channel, and the ones handed to this loop that it
               did not take, now or when they are given back. No loop is needed
               for this: the loop may not even start again. *)
            if not !drained then Atomic.set death (Some exn);
            Channel.kill requests (fun r ->
              ignore (Ivar.try_reject r.reply Stopped));
            Hashtbl.iter
              (fun _ reply -> ignore (Ivar.try_reject reply exn))
              in_flight;
            Hashtbl.reset in_flight;
            Ivar.reject stopped exn)
    in
    {requests; stopped; domain}

  let call t req =
    match self () with
    | exception Loop_retired -> Lwt.fail Loop_retired
    | _ ->
        let reply = Ivar.create () in
        let canceled = Atomic.make false in
        let p =
          Lwt.bind
            (handle_closed (Channel.push t.requests {req; reply; canceled}))
            (fun () -> Ivar.await reply)
        in
        Lwt.on_cancel p (fun () -> Atomic.set canceled true);
        p

  let try_call t req =
    match self () with
    | exception Loop_retired -> `Ok (Lwt.fail Loop_retired)
    | _ -> (
        let reply = Ivar.create () in
        let canceled = Atomic.make false in
        match Channel.try_push t.requests {req; reply; canceled} with
        | `Ok ->
            let p = Ivar.await reply in
            Lwt.on_cancel p (fun () -> Atomic.set canceled true);
            `Ok p
        | `Full -> `Full
        | `Closed -> `Stopped)

  let queue_length t = Channel.length t.requests
  let is_stopped t = Channel.is_closed t.requests

  let stop t =
    Channel.close t.requests;
    await_and_join t.stopped t.domain

  let with_service ?capacity ?max_concurrency ?dispose ~init handler f =
    let svc = create ?capacity ?max_concurrency ?dispose ~init handler in
    Lwt.finalize (fun () -> f svc) (fun () -> Lwt.no_cancel (stop svc))
end

(* +-----------------------------------------------------------------+
   | Running work on other domains                                   |
   +-----------------------------------------------------------------+ *)

(* Worker domains taking jobs from one bounded queue, without running an Lwt
   loop. Lwt callers wait in [room] when the queue is full, and workers wait on
   a condition variable when it is empty. *)
module Workers = struct
  type job = {run : unit -> unit; fail : exn -> unit}

  type job_queue =
    { guard : Stdlib.Mutex.t
    ; not_empty : Stdlib.Condition.t
    ; capacity : int
    ; items : job queue
    ; room : unit waiters
    ; mutable size : int
    ; mutable reserved : int
    ; mutable closed : bool
    ; runner : ((unit -> unit) -> unit) option
      (* The [run] given to [create]. Each job pushed is then taken by a task
         given to it, not by a worker domain. The fields below serve only this
         case. *)
    ; mutable calls : int (* Calls of the runner not returned yet. *)
    ; mutable running : int (* Jobs taken by a task, not yet finished. *)
    ; mutable failure : exn option
      (* The first exception that [stop] rejects with. *)
    ; idle : unit Ivar.t
      (* Resolved once the queue is closed, with no job queued or running, and
         no call of the runner pending. *)
    }

  let q_create ~capacity ~runner =
    { guard = Stdlib.Mutex.create ()
    ; not_empty = Stdlib.Condition.create ()
    ; capacity
    ; items = queue_create ()
    ; room = waiters_create ()
    ; size = 0
    ; reserved = 0
    ; closed = false
    ; runner
    ; calls = 0
    ; running = 0
    ; failure = None
    ; idle = Ivar.create () }

  let q_is_idle_locked q =
    q.closed && q.size = 0 && q.running = 0 && q.calls = 0

  let q_record_failure_locked q exn =
    if Option.is_none q.failure then q.failure <- Some exn

  (* Called outside the lock, with the result of [q_is_idle_locked]. *)
  let q_settle_idle q idle = if idle then ignore (Ivar.try_resolve q.idle ())

  (* Closes the queue, and takes the callers waiting for room, to be rejected
     outside the lock. *)
  let q_close_locked q =
    if q.closed
    then [], []
    else begin
      q.closed <- true;
      Stdlib.Condition.broadcast q.not_empty;
      waiters_take_all q.room
    end

  (* With a runner, counts the call of the runner that [q_submit] makes for
     the job, once the lock is released. *)
  let q_enqueue_locked q job =
    queue_push q.items job;
    q.size <- q.size + 1;
    if Option.is_some q.runner then q.calls <- q.calls + 1;
    Stdlib.Condition.signal q.not_empty

  let q_reserve_locked q =
    if q.size + q.reserved >= q.capacity
    then None
    else
      match waiters_pop q.room with
      | None -> None
      | Some w ->
          q.reserved <- q.reserved + 1;
          Some w

  let rec q_wake_reserved q = function
    | None -> ()
    | Some w -> wake w () ~on_dead:(fun () -> q_release_reservation q)

  and q_release_reservation q =
    Stdlib.Mutex.lock q.guard;
    q.reserved <- q.reserved - 1;
    let next = q_reserve_locked q in
    Stdlib.Mutex.unlock q.guard;
    q_wake_reserved q next

  let q_wake_closed_room room =
    iter_all
      (fun w ->
         wake_with w
           ~resolve:(fun r -> Lwt.wakeup_later_exn r Channel.Closed)
           ~on_dead:no_give_back)
      (waiters_assemble room)

  (* With a runner. Takes a job without waiting: the task that takes it was
     given to the runner when the job was pushed. *)
  let q_take_now q =
    Stdlib.Mutex.lock q.guard;
    match queue_pop q.items with
    | Some job ->
        q.size <- q.size - 1;
        q.running <- q.running + 1;
        let next = q_reserve_locked q in
        Stdlib.Mutex.unlock q.guard;
        Some (job, next)
    | None ->
        Stdlib.Mutex.unlock q.guard;
        None

  let q_finish q failures =
    Stdlib.Mutex.lock q.guard;
    q.running <- q.running - 1;
    List.iter (q_record_failure_locked q) failures;
    let idle = q_is_idle_locked q in
    Stdlib.Mutex.unlock q.guard;
    q_settle_idle q idle

  (* The task given to the runner: runs one queued job. As many tasks are
     given as jobs are pushed, so each job is taken by one of them, though not
     necessarily by the one given when it was pushed. An exception that
     [Lwt.Exception_filter] lets through is recorded for [stop] and raised
     again for the runner to handle; [raised] keeps it, so that [q_submit]
     knows it if the runner raises it in turn. The job runs even if waking the
     next caller waiting for room fails (its loop could not be notified):
     once taken, it would otherwise never be answered. *)
  let q_task q started raised () =
    Atomic.set started true;
    match q_take_now q with
    | None -> ()
    | Some (job, next) -> (
        let woken =
          match q_wake_reserved q next with
          | () -> None
          | exception exn -> Some (exn, Printexc.get_raw_backtrace ())
        in
        let ran =
          match job.run () with
          | () -> None
          | exception exn -> Some (exn, Printexc.get_raw_backtrace ())
        in
        q_finish q (List.filter_map (Option.map fst) [woken; ran]);
        match if Option.is_some ran then ran else woken with
        | None -> ()
        | Some (exn, bt) ->
            Atomic.set raised (Some exn);
            Printexc.raise_with_backtrace exn bt)

  (* A call of the runner returned. If the runner refused the task for [job]
     (it was shut down, for example), one queued job will never be taken:
     [job] if it is still queued, or else the oldest one ([job] was taken by
     the task of an earlier job). It is rejected with [Stopped], and the queue
     is closed, as when the last worker domain dies. Removing [job] is linear
     in the length of the queue, at most [capacity], on a rare path. *)
  let q_returned q job outcome =
    Stdlib.Mutex.lock q.guard;
    q.calls <- q.calls - 1;
    let orphan, room =
      match outcome with
      | `Returned -> None, ([], [])
      | `Raised exn ->
          q_record_failure_locked q exn;
          None, ([], [])
      | `Refused exn ->
          q_record_failure_locked q exn;
          let orphan =
            if queue_remove q.items job then Some job else queue_pop q.items
          in
          if Option.is_some orphan then q.size <- q.size - 1;
          orphan, q_close_locked q
    in
    let idle = q_is_idle_locked q in
    Stdlib.Mutex.unlock q.guard;
    iter_all
      (fun f -> f ())
      [ (fun () -> q_wake_closed_room room)
      ; (fun () -> Option.iter (fun job -> job.fail Stopped) orphan)
      ; (fun () -> q_settle_idle q idle) ]

  (* Called outside the lock once [job] is pushed with [q_enqueue_locked]: the
     runner may run the task at once, on this thread. If the runner raises
     before the task starts, it refused it. If it raises after, the exception
     is recorded for [stop], unless it is the one the task raised, which is
     recorded already, and has rejected its call: an inline runner should not
     make the caller fail as well. *)
  let q_submit q job =
    match q.runner with
    | None -> ()
    | Some run ->
        let started = Atomic.make false and raised = Atomic.make None in
        let outcome =
          match run (q_task q started raised) with
          | () -> `Returned
          | exception exn -> (
              if not (Atomic.get started)
              then `Refused exn
              else
                match Atomic.get raised with
                | Some e when e == exn -> `Returned
                | _ -> `Raised exn)
        in
        q_returned q job outcome

  let q_push_reserved q job =
    Stdlib.Mutex.lock q.guard;
    q.reserved <- q.reserved - 1;
    if q.closed
    then begin
      Stdlib.Mutex.unlock q.guard;
      Lwt.fail Channel.Closed
    end
    else begin
      q_enqueue_locked q job;
      Stdlib.Mutex.unlock q.guard;
      q_submit q job;
      Lwt.return_unit
    end

  let q_push q job =
    let rec attempt waiter =
      Stdlib.Mutex.lock q.guard;
      if q.closed
      then begin
        Stdlib.Mutex.unlock q.guard;
        Lwt.fail Channel.Closed
      end
      else if q.size + q.reserved < q.capacity
      then begin
        q_enqueue_locked q job;
        Stdlib.Mutex.unlock q.guard;
        q_submit q job;
        Lwt.return_unit
      end
      else
        match waiter with
        | None ->
            Stdlib.Mutex.unlock q.guard;
            with_new_waiter attempt
        | Some w ->
            waiters_push q.room w;
            Stdlib.Mutex.unlock q.guard;
            on_cancel_withdraw w ~withdraw:(fun () ->
              Stdlib.Mutex.lock q.guard;
              waiters_withdraw q.room w;
              Stdlib.Mutex.unlock q.guard);
            Lwt.bind w.w_promise (fun () -> q_push_reserved q job)
    in
    attempt None

  let q_try_push q job =
    Stdlib.Mutex.lock q.guard;
    if q.closed
    then begin
      Stdlib.Mutex.unlock q.guard;
      `Closed
    end
    else if q.size + q.reserved < q.capacity
    then begin
      q_enqueue_locked q job;
      Stdlib.Mutex.unlock q.guard;
      q_submit q job;
      `Ok
    end
    else begin
      Stdlib.Mutex.unlock q.guard;
      `Full
    end

  (* Returns the job with the caller waiting for room to wake, which the
     worker wakes itself: the job must run even if that fails. *)
  let q_take_blocking q =
    Stdlib.Mutex.lock q.guard;
    let rec wait () =
      match queue_pop q.items with
      | Some job ->
          q.size <- q.size - 1;
          let next = q_reserve_locked q in
          Stdlib.Mutex.unlock q.guard;
          Some (job, next)
      | None ->
          if q.closed
          then begin
            Stdlib.Mutex.unlock q.guard;
            None
          end
          else begin
            Stdlib.Condition.wait q.not_empty q.guard;
            wait ()
          end
    in
    wait ()

  let q_close q =
    Stdlib.Mutex.lock q.guard;
    let room = q_close_locked q in
    let idle = q_is_idle_locked q in
    Stdlib.Mutex.unlock q.guard;
    iter_all
      (fun f -> f ())
      [(fun () -> q_wake_closed_room room); (fun () -> q_settle_idle q idle)]

  (* The last worker died: the jobs still queued did not run. *)
  let q_kill q =
    Stdlib.Mutex.lock q.guard;
    let items = queue_take_all q.items in
    q.size <- 0;
    let room = q_close_locked q in
    Stdlib.Mutex.unlock q.guard;
    iter_all
      (fun f -> f ())
      [ (fun () -> q_wake_closed_room room)
      ; (fun () ->
          iter_all (fun job -> job.fail Stopped) (queue_assemble items)) ]

  type t = {jobs : job_queue; workers : (unit Domain.t * unit Ivar.t) array}

  (* A job obeys [Lwt.Exception_filter]: an exception the filter lets through
     terminates this worker and is reported through [done_], so that [stop]
     rejects with it. When the last live worker dies, [jobs] is killed so that
     queued and later calls are rejected with [Stopped] instead of waiting
     forever. If waking the next caller waiting for room fails (its loop could
     not be notified), the job taken runs all the same, since nobody else would
     answer it, and then the exception terminates the worker in the same
     way. *)
  let worker jobs alive done_ () =
    let rec work () =
      match q_take_blocking jobs with
      | None -> ()
      | Some (job, next) ->
          (match q_wake_reserved jobs next with
          | () -> job.run ()
          | exception exn ->
              let bt = Printexc.get_raw_backtrace () in
              job.run ();
              Printexc.raise_with_backtrace exn bt);
          work ()
    in
    match work () with
    | () ->
        ignore (Atomic.fetch_and_add alive (-1));
        Ivar.resolve done_ ()
    | exception exn ->
        if Atomic.fetch_and_add alive (-1) = 1 then q_kill jobs;
        Ivar.reject done_ exn

  let spawn_workers ~capacity count =
    let jobs = q_create ~capacity ~runner:None in
    let alive = Atomic.make count in
    let spawned = ref [] in
    (try
       for _ = 1 to count do
         let done_ = Ivar.create () in
         let d = Domain.spawn (worker jobs alive done_) in
         spawned := (d, done_) :: !spawned
       done
     with exn ->
       (* A domain could not be spawned: the others are stopped, so that none
          waits for work forever. *)
       let bt = Printexc.get_raw_backtrace () in
       q_close jobs;
       List.iter (fun (d, _) -> Domain.join d) !spawned;
       Printexc.raise_with_backtrace exn bt);
    {jobs; workers = Array.of_list (List.rev !spawned)}

  let create ?(capacity = 64) ?domains ?run () =
    if capacity < 1 then invalid_arg "Lwt_multicore.Workers.create";
    match run, domains with
    | Some _, Some _ -> invalid_arg "Lwt_multicore.Workers.create"
    | Some _, None -> {jobs = q_create ~capacity ~runner:run; workers = [||]}
    | None, Some n when n > 0 -> spawn_workers ~capacity n
    | None, Some _ -> invalid_arg "Lwt_multicore.Workers.create"
    | None, None ->
        spawn_workers ~capacity (max 1 (Domain.recommended_domain_count () - 1))

  let queue_length t =
    Stdlib.Mutex.lock t.jobs.guard;
    let n = t.jobs.size in
    Stdlib.Mutex.unlock t.jobs.guard;
    n

  let is_stopped t =
    Stdlib.Mutex.lock t.jobs.guard;
    let closed = t.jobs.closed in
    Stdlib.Mutex.unlock t.jobs.guard;
    closed

  let make_job f x =
    let result = Ivar.create () in
    let canceled = Atomic.make false in
    (* Runs on a worker. The result travels as data. *)
    let run () =
      if not (Atomic.get canceled)
      then
        match f x with
        | v -> ignore (Ivar.try_resolve result v)
        | exception exn ->
            let bt = Printexc.get_raw_backtrace () in
            ignore (Ivar.try_reject result exn);
            if not (Lwt.Exception_filter.run exn)
            then Printexc.raise_with_backtrace exn bt
    in
    let fail exn = ignore (Ivar.try_reject result exn) in
    result, canceled, {run; fail}

  let detach t f x =
    match self () with
    | exception Loop_retired -> Lwt.fail Loop_retired
    | _ ->
        let result, canceled, job = make_job f x in
        let p =
          Lwt.bind
            (handle_closed (q_push t.jobs job))
            (fun () -> Ivar.await result)
        in
        Lwt.on_cancel p (fun () -> Atomic.set canceled true);
        p

  let try_detach t f x =
    match self () with
    | exception Loop_retired -> `Ok (Lwt.fail Loop_retired)
    | _ -> (
        let result, canceled, job = make_job f x in
        match q_try_push t.jobs job with
        | `Ok ->
            let p = Ivar.await result in
            Lwt.on_cancel p (fun () -> Atomic.set canceled true);
            `Ok p
        | `Full -> `Full
        | `Closed -> `Stopped)

  let stop t =
    q_close t.jobs;
    match t.jobs.runner with
    | None ->
        Lwt.join
          (Array.to_list
             (Array.map (fun (d, done_) -> await_and_join done_ d) t.workers))
    | Some _ ->
        Lwt.bind (Ivar.await t.jobs.idle) (fun () ->
          Stdlib.Mutex.lock t.jobs.guard;
          let failure = t.jobs.failure in
          Stdlib.Mutex.unlock t.jobs.guard;
          match failure with
          | None -> Lwt.return_unit
          | Some exn -> Lwt.fail exn)

  let with_workers ?capacity ?domains ?run f =
    let w = create ?capacity ?domains ?run () in
    Lwt.finalize (fun () -> f w) (fun () -> Lwt.no_cancel (stop w))
end
