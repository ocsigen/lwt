(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* [Lwt_dls] and [Lwt.Private] are internal to the Lwt packages. This module
   uses [Lwt_dls] for its per-domain values, and [Lwt.Private] to find the owner
   of a promise in [adopt]. *)
[@@@alert "-trespassing"]

module Lwt_dls = Lwt_dls
module Private = Lwt.Private

[@@@alert "+trespassing"]

(* Overview

   Each domain that uses this module has a loop handle, of type [loop]. The
   handle lets the other threads and domains hand work to the Lwt loop of the
   domain.

   - Posting: any thread of any domain can post a job to a loop. The job goes
     into the inbox of the loop, a lock-free queue.
   - Waking up: after pushing a job into the inbox, the poster sends the
     notification of the loop, unless one is already pending (see [armed]).
     The notification wakes up the loop.
   - Draining: the handler of the notification runs the jobs of the inbox, on
     the domain of the loop. We call this draining the inbox.
   - Retiring: when its domain exits, the loop is retired. Its inbox is closed,
     and the jobs left in it are abandoned. The loop of the main domain is
     never retired.

   Only plain data and closures cross domains. A promise is only used on the
   domain that owns it. To resolve a promise of another domain, a thread posts
   a job to the loop of that domain. *)

(* [Inbox] is the queue of jobs posted to a loop, a lock-free queue from
   Saturn. Any thread of any domain can push to it, and only the loop pops from
   it. Once the loop is retired, the queue is closed, and a push raises
   [Inbox.Closed]. *)
module Inbox = Saturn.Single_consumer_queue

(* A [job] is a piece of work posted to a loop.

   The loop calls [run] when it drains its inbox. If the loop is retired before
   running the job, it calls [abandon] instead. When [run] would hand a
   resource over (a mutex, or an item of a channel), [abandon] gives the
   resource back. *)
type job = {run : unit -> unit; abandon : unit -> unit}

(* An [inbox_item] is a job, or a mark.

   Each call of [drain] pushes a mark into the inbox, and stops when it pops
   this mark (see [drain]). The mark is a new [unit ref], and [drain]
   recognizes it by physical equality. The compiler never shares two
   allocations of a mutable value, so two calls of [drain] always have distinct
   marks. *)
type inbox_item = Job of job | Mark of unit ref

(* A [followed] record describes a promise that another loop, the follower,
   waits for (see [follow]). [on_retire] tells the follower that the loop of
   the promise is retired. [on_cancel] runs when the follower cancels. *)
type followed = {on_retire : unit -> unit; on_cancel : unit -> unit}

type loop =
  { domain_id : int
    (* [domain_id] is the id of the domain of the loop. This domain owns the
       promises of the loop. *)
  ; inbox : inbox_item Inbox.t
  ; armed : bool Atomic.t
    (* [armed] is [true] when a notification has been sent to wake up the loop,
       and the loop has not started draining its inbox yet.

       A post sends a notification only when it changes [armed] from [false]
       to [true]. When many jobs are posted before the loop drains its inbox,
       only the first post sends a notification. [drain] sets [armed] back to
       [false] before it pops the first job, so that the next post sends a new
       notification. *)
  ; notification : Lwt_unix.notification
    (* [notification] wakes up the loop. The domain of the loop created it, so
       sending it wakes up this domain, whichever domain sends it. *)
  ; retired : bool Atomic.t
    (* [retired] is [true] once the loop is retired. [retire_loop] sets it
       before it closes the inbox. *)
  ; followed : (int, followed) Hashtbl.t
    (* [followed] holds the promises of this loop that other loops follow (see
       [follow]). An entry stays until the promise is resolved, the follower
       cancels, or the loop is retired. Only the domain of the loop accesses
       this table. *)
  }

exception Loop_retired

(* [drain inbox armed ~wake_again] runs the jobs of [inbox]. [drain] is the
   handler of the notification of the loop. It runs on the domain of the loop,
   with no lock held. [wake_again] sends a new notification to the loop. *)
let drain inbox armed ~wake_again =
  Atomic.set armed false;
  (* [drain] only runs the jobs that were in the inbox when it started. The
     jobs posted meanwhile come after [mark], and wait for the next call of
     [drain], so that I/O and timers can run in between. [drain] sets [armed]
     to [false] before it pushes [mark]. A post made after that sends the
     notification for the next call, unless an earlier post already sent
     it.

     An exception may end [drain] before it pops [mark]. The next call of
     [drain] skips this mark, since it differs from its own. *)
  let mark = ref () in
  (try Inbox.push inbox (Mark mark) with Inbox.Closed -> ());
  let rec go () =
    match Inbox.pop_opt inbox with
    | Some (Mark r) when r == mark -> ()
    | Some (Mark _) -> go ()
    | Some (Job job) ->
        (* As with an Lwt callback, an exception raised by a job goes to
           [Lwt.async_exception_hook], and the drain goes on. *)
        (try job.run ()
         with exn when Lwt.Exception_filter.run exn ->
           !Lwt.async_exception_hook exn);
        go ()
    | None -> ()
    | exception Inbox.Closed -> ()
  in
  (* Some exceptions end [drain], and the loop: those that
     [Lwt.Exception_filter] lets through (by default, the runtime exceptions),
     and those that [Lwt.async_exception_hook] raises. The jobs left in the
     inbox would then wait for a notification that this call of [drain] has
     already consumed. [wake_again] sends a new notification, so that [drain]
     runs these jobs the next time the loop runs. *)
  try go ()
  with exn ->
    let bt = Printexc.get_raw_backtrace () in
    wake_again ();
    Printexc.raise_with_backtrace exn bt

(* [abandon_all inbox] calls [abandon] on each job left in [inbox], instead of
   [run]. [retire_loop] calls it on the domain of the loop. No [abandon]
   function resolves a promise of the retired loop. *)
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

(* [arm armed notification] sets [armed] to [true] and sends [notification],
   unless [armed] is already [true]. A post calls [arm] after pushing its job,
   so that the loop sees the job when it wakes up. If sending fails, [arm] sets
   [armed] back to [false], so that the next post tries again. *)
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

(* The registry maps a domain id to the state of the loop of this domain.
   [adopt] uses it to post to the loop that owns a promise, from the domain id
   of the promise.

   - [Running l]: the domain has created its loop handle [l].
   - [Waiting jobs]: the domain has not created its loop handle yet. The jobs
     posted to it wait in the registry, newest first, and move to its inbox
     when the handle is created.
   - [Retired]: the loop is retired. Domain ids are never reused, so this
     state is final.

   A domain registers its loop when it creates its loop handle (see [register]
   and [domain_loop]). [Lwt_main.run] creates the handle when it starts (see
   the [Lwt_main.on_loop_start] hook below), if it does not exist yet.

   An entry is never removed. The entry of a retired loop takes a few words.
   The entry of a domain that never creates a loop handle keeps all the jobs
   posted to it, and never runs them. *)
type entry =
  | Running of loop
  | Waiting of job list (* Newest first. *)
  | Retired

let registry : (int, entry) Hashtbl.t = Hashtbl.create 8
let registry_mutex = Mutex.create ()

(* [with_registry f] runs [f] with [registry_mutex] held, and releases the mutex
   even if [f] raises. [f] may grow the table, a large allocation that may
   raise [Out_of_memory]. The other critical sections of this module only
   allocate small blocks, and do not protect against asynchronous exceptions
   such as [Out_of_memory] or [Break].

   The callers of [with_registry] make [f] return a decision, and act on it
   once the lock is released. *)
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

(* [register l] adds the loop [l] to the registry. It runs on the domain of
   [l], normally once. When two threads of the domain create the loop handle at
   the same time, the second one finds [Running existing], and [register] keeps
   [existing].

   The jobs waiting for the loop move to its inbox, oldest first. This happens
   with the lock held, so that these jobs come before the jobs posted once the
   loop is [Running]. Only the notification is sent after the lock is
   released. *)
let register l =
  let outcome =
    with_registry (fun () ->
      match Hashtbl.find_opt registry l.domain_id with
      | Some Retired -> `Retired
      | Some (Running existing) -> `Existing existing
      | Some (Waiting jobs) ->
          (* The inbox is new, so [Inbox.push] cannot raise [Inbox.Closed]. *)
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

(* [post_to_domain domain_id job] posts [job] to the loop of domain
   [domain_id]. If this loop has not started yet, [job] waits in the registry.
   @raise Loop_retired if this loop is retired. *)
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

(* [give_up_followed l] runs once [l] is retired. The loop [l] may never run
   again, and its followed promises may stay pending forever. [give_up_followed]
   empties the [followed] table of [l], and tells each follower to reject its
   promise with [Loop_retired]. *)
let give_up_followed l =
  let pending = Hashtbl.fold (fun _ f acc -> f :: acc) l.followed [] in
  Hashtbl.reset l.followed;
  List.iter
    (fun f -> try f.on_retire () with exn -> !Lwt.async_exception_hook exn)
    pending

(* [retire_loop l] runs when the domain of [l] exits (see
   [Lwt_unix.at_loop_exit]). It runs after the exit hooks of [Lwt_main],
   because the exit hooks may still post jobs to the inbox.

   [retire_loop] closes the inbox, so that a later [Loop.post] raises
   [Loop_retired] instead of losing its job. *)
let retire_loop l =
  Atomic.set l.retired true;
  Inbox.close l.inbox;
  abandon_all l.inbox;
  give_up_followed l;
  retire l.domain_id;
  Lwt_unix.stop_notification l.notification

(* [main_loop] is the loop of the main domain, once it is created. The
   [on_fork_child] hook below uses it. [Lwt_unix.fork] fails once a domain has
   been spawned, so the child of a fork has no other loop. *)
let main_loop : loop option Atomic.t = Atomic.make None

let domain_loop : loop Lwt_dls.t =
  Lwt_dls.new_key (fun () ->
    (* Once the domain has exited, nothing could wake up a new loop. *)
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

(* The hook below makes every [Lwt_main.run] create the loop handle of its
   domain, which registers the loop. [adopt] then needs no setup. A program
   that does not link this module pays nothing. *)
let () =
  (Lwt_main.on_loop_start [@alert "-trespassing"]) (fun () ->
    (* A [Domain.at_exit] callback may run the loop after its retirement. The
       loop then runs, but other domains cannot post to it. *)
    try ignore (self ()) with Loop_retired -> ())

(* The child of a fork drops the notifications that were pending in the
   parent, so it may have lost the notification of its loop. When [armed] is
   [true], the child sends the notification again.

   The inbox of the child is a copy of the inbox of the parent. The child runs
   these jobs too, since its memory is a copy of the memory of the parent, in
   which these jobs have not run yet. *)
let () =
  (Lwt_unix.on_fork_child [@alert "-trespassing"]) (fun () ->
    match Atomic.get main_loop with
    | Some l when Atomic.get l.armed ->
        Lwt_unix.send_notification l.notification
    | Some _ | None -> ())

(* [post_work] implements [Loop.post]. Its job hands no resource over, so
   [abandon] has nothing to give back. *)
let post_work loop f = post loop {run = f; abandon = ignore}

(* +-----------------------------------------------------------------+
   | A value several loops can wait for                              |
   +-----------------------------------------------------------------+ *)

(* Waiters

   The shared primitives below ([Ivar], [Mutex], [Semaphore], [Condition],
   [Channel] and [Workers]) keep their state under a lock, and keep the loops
   that wait for them in queues of waiters.

   A waiter holds a promise of the loop that waits, with what is needed to
   resolve it. The promise is only used on the domain of its loop: another
   domain resolves it by posting a job to this loop (see [wake_with]). Serving
   a waiter means choosing it to receive a resource or a value, and then
   resolving its promise.

   A critical section of these primitives does a bounded amount of work,
   except reversing a list, compacting a queue of waiters, or removing a
   refused job in [Workers]. It performs no Lwt operation. Its only system
   calls are on the condition variable of [Workers]. *)

type 'a waiter =
  { w_loop : loop
  ; w_thread : int
    (* [w_thread] is the id of the system thread that created the waiter. Only
       this thread may resolve the promise of the waiter directly. Another
       thread of the same domain posts to the loop, even when no loop is
       running: the creator may be about to call [Lwt_main.run]. *)
  ; w_promise : 'a Lwt.t
  ; w_resolver : 'a Lwt.u
  ; mutable w_withdrawn : bool
    (* [w_withdrawn] is [true] once the promise is canceled and the waiter is
       withdrawn from its queue (see [waiters]). The lock of the queue protects
       it. *)
  ; mutable w_epoch : int
    (* [w_epoch] is the epoch of the queue when the waiter entered it, or -1
       before it enters the queue and once [waiters_pop] removes it (see
       [waiters]). The lock of the queue protects it. *)
  ; w_state : int Atomic.t
    (* [w_state] is one of [waiting], [canceled], [served] and [settled]. It
       decides the race between serving and canceling the waiter (see
       [wake_with]). *)
  ; mutable w_give_back : unit -> unit
    (* [w_give_back] gives back what was served to the waiter. [cancel_waiter]
       calls it when the promise of the waiter is canceled after the waiter
       was served, and before the promise is resolved. The server writes
       [w_give_back] before it sets [w_state] to [served]. A thread that sees
       [served] then also sees [w_give_back]. *)
  }

let waiting = 0
let canceled = 1
let served = 2
let settled = 3
let no_give_back () = ()

(* [new_waiter ()] creates a waiter for the loop of the calling domain. It is
   always called with no lock held: creating a promise is an Lwt operation, and
   [self ()] may create the loop handle, which creates a notification and takes
   the lock of the registry.
   @raise Loop_retired if the loop of the calling domain is retired, since
   nobody could resolve the promise of the waiter. *)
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

let with_new_waiter attempt =
  match new_waiter () with
  | w -> attempt (Some w)
  | exception (Loop_retired as exn) -> Lwt.fail exn

(* [wake_with w ~resolve ~on_dead] serves the waiter [w]: [resolve] resolves
   the promise of [w], on the loop of [w]. If [w] cannot take what it is
   served, [on_dead] hands it on, for instance to the next waiter. [on_dead]
   may run on any domain.

   The server chooses [w] with the lock held, and calls [wake_with] once the
   lock is released. The domain of [w] may cancel [w] at any time. [w_state]
   decides who gets the resource, by compare-and-set, as in Eio:

   - [wake_with] moves [w] from [waiting] to [served]. If [w] is already
     [canceled], [wake_with] calls [on_dead] instead.
   - [cancel_waiter] moves [w] from [waiting] to [canceled]. If [w] is
     already [served], it moves [w] to [settled] and calls [w_give_back].
   - [deliver] moves [w] from [served] to [settled], and resolves the promise
     of [w]. It runs at once, or as a job posted to the loop of [w].
   - [give_back] moves [w] from [served] to [settled], and calls [on_dead]. It
     runs when the loop of [w] is retired before it runs [deliver], or when
     the post to this loop fails.
   Only the function that moves [w] to [settled] delivers the resource or
   gives it back.

   [deliver] also gives the resource back when the promise of [w] is no
   longer pending. This happens when [Lwt.cancel] cancels [w] together with
   the holder of the resource. [Lwt.cancel] rejects all the promises it
   reaches before it runs their callbacks. The holder can then release the
   resource and serve [w] before the cancellation callback of [w] runs.

   Unlike in Eio, a canceled waiter does not keep what it was served. Its
   promise is rejected, so nobody would ever release the resource. *)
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
    (* [wake_with] resolves the promise at once only on the domain of [w], on
       the thread that created [w], and only if no other thread is running the
       loop. Any other thread posts to the loop. The post wakes the loop up
       even if [Lwt_main.run] starts at the same time. *)
    if
      (not (Atomic.get w.w_loop.retired))
      && w.w_loop.domain_id = (Domain.self () :> int)
      && w.w_thread = Thread.id (Thread.self ())
      && (Lwt_main.running_on_same_thread_as_loop [@alert "-trespassing"]) ()
    then deliver ()
    else
      (* If the loop is retired before running the job, [give_back] returns
         the resource, which [w] will never take. When the loop is already
         retired, the post fails and [give_back] runs at once, even on the
         domain of [w]. *)
      try post w.w_loop {run = deliver; abandon = give_back}
      with Loop_retired -> give_back ()
  end

let wake w v ~on_dead =
  wake_with w ~resolve:(fun r -> Lwt.wakeup_later r v) ~on_dead

(* [cancel_waiter w ~withdraw] is the other half of the race (see [wake_with]).
   It runs when the promise of [w] is canceled, on the domain of [w].
   [withdraw] takes the lock of the queue of [w], and withdraws [w] from it. *)
let cancel_waiter w ~withdraw =
  if Atomic.compare_and_set w.w_state waiting canceled
  then withdraw ()
  else if Atomic.compare_and_set w.w_state served settled
  then w.w_give_back ()

let on_cancel_withdraw w ~withdraw =
  Lwt.on_cancel w.w_promise (fun () -> cancel_waiter w ~withdraw)

(* [iter_all f l] applies [f] to each element of [l], even if [f] raises for
   some of them. It raises the first exception again at the end. It is used to
   wake up several waiters that are already out of their queue: a waiter that
   was skipped would never be woken up. *)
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

(* An ['a queue] is a first-in, first-out queue, kept as two lists: [front]
   holds the first elements in order, and [back] holds the last elements in
   reverse order. *)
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

(* [queue_take_all q] empties [q] in constant time. It returns the two lists of
   [q], which the caller assembles with [queue_assemble] once the lock is
   released. *)
let queue_take_all q =
  let front = q.front and back = q.back in
  q.front <- [];
  q.back <- [];
  front, back

let queue_assemble (front, back) = front @ List.rev back

(* [queue_remove q x] removes [x] from [q]. It returns [true] if [x] was in
   [q], and [false] otherwise. It compares elements by physical equality, and
   takes linear time. *)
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

(* [waiters] is a queue of waiters with lazy cancellation.

   Withdrawing a canceled waiter only sets its [w_withdrawn] flag, so that
   withdrawing takes constant time. [waiters_pop] and [waiters_assemble] skip
   the withdrawn waiters. When there are more than 8 withdrawn waiters, and
   more withdrawn waiters than live waiters, [waiters_withdraw] removes the
   withdrawn waiters from the queue.

   [live] and [withdrawn] count the waiters of each kind in the queue. A waiter
   canceled after it left the queue must not change these counts. A waiter
   leaves the queue in two ways: [waiters_pop] removes it alone, or
   [waiters_take_all] takes it with all the others. [epoch] tells whether a
   waiter is still in the queue:
   - each waiter records in [w_epoch] the [epoch] of the queue it enters;
   - [waiters_take_all] starts a new epoch;
   - [waiters_pop] sets the [w_epoch] of the waiter it removes to -1.
   A waiter is in the queue when its [w_epoch] is the [epoch] of the queue. *)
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

(* [waiters_take_all ws] empties [ws] in constant time. [waiters_assemble]
   drops the withdrawn waiters later, once the lock is released.
   [waiters_assemble] can read the [w_withdrawn] flag of these waiters without
   the lock: once the epoch has changed, [waiters_withdraw] no longer writes
   this flag. *)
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

  (* [wake_all] skips a waiter whose loop is retired (see [wake_with]). *)
  let wake_all waiters result =
    let resolve r =
      match result with
      | Ok v -> Lwt.wakeup_later r v
      | Error e -> Lwt.wakeup_later_exn r e
    in
    iter_all (fun w -> wake_with w ~resolve ~on_dead:no_give_back) waiters

  (* [settle t state] sets the state of [t] to [state] if [t] is pending, and
     returns the waiters to wake up. The caller wakes them up once the lock is
     released. If [t] is already settled, [settle] returns [None]. *)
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
    (* When [t] is already settled, [await] returns at once, and allocates
       nothing but the promise. It only creates a waiter when [t] is
       pending. *)
    let rec attempt waiter =
      Mutex.lock t.mutex;
      match t.state, waiter with
      | Fulfilled v, _ -> Mutex.unlock t.mutex; Lwt.return v
      | Rejected e, _ -> Mutex.unlock t.mutex; Lwt.fail e
      | Pending, None -> Mutex.unlock t.mutex; with_new_waiter attempt
      | Pending, Some w ->
          waiters_push t.waiters w;
          Mutex.unlock t.mutex;
          (* Canceling the promise only withdraws this waiter. It does not
             affect [t] and its other waiters. *)
          on_cancel_withdraw w ~withdraw:(fun () -> withdraw t w);
          w.w_promise
    in
    attempt None
end

(* [await_and_join done_ domain] waits for [done_], which is settled when the
   work of [domain] has ended. It then joins [domain] in an [Lwt_preemptive]
   thread, so that the calling loop keeps running during the join. Since
   [await_and_join] first waits for [done_], the thread is only busy while the
   domain terminates. If [done_] is rejected, [await_and_join] joins [domain],
   and then fails with the exception of [done_].

   If the wait is canceled, [await_and_join] fails without joining. A later
   call joins the domain.

   A loop or a service that stops itself calls [await_and_join] on its own
   domain. [await_and_join] does not join then: a thread of the domain that
   joined the domain would keep it from terminating. A later call from another
   domain joins it. *)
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

(* [follow_keys] generates the keys of the [followed] tables. The follower
   creates the key, so that it can name the promise when it cancels. *)
let follow_keys = Atomic.make 0

(* [follow ~send ~cancel start] runs [start ()] on the loop that [send] posts
   to, the target. The calling loop is the follower. [follow] returns a promise
   of the follower that gets the outcome of the promise returned by
   [start ()].

   The target posts the outcome to the follower, which resolves its own
   promise. Each promise is only used by its own loop, so no lock is needed.
   An outcome that arrives after the follower canceled is dropped:
   [Lwt.wakeup_later_result] does nothing on a canceled promise.

   The target keeps the promise returned by [start ()] in its [followed] table
   until one of three events:
   - the promise is resolved;
   - the target is retired, and the follower gets [Loop_retired];
   - the follower cancels, and the target cancels the promise too if [cancel]
     is [true].
   The event that happens first removes the entry. The later events find no
   entry, and do nothing. For instance, a [Domain.at_exit] callback may
   resolve the promise after the target is retired.

   If the target or the follower is already retired, the returned promise is
   rejected with [Loop_retired] at once, since the outcome could not come
   back. *)
let follow ~send ~cancel start =
  match self () with
  | exception Loop_retired -> Lwt.fail Loop_retired
  | follower -> (
      let mine, u = Lwt.task () in
      let key = Atomic.fetch_and_add follow_keys 1 in
      (* [wanted] is [true] until the follower cancels. Once it is [false],
         [run] no longer calls [start]. *)
      let wanted = Atomic.make true in
      (* [answer] runs on the target. It posts the outcome to the follower,
         which resolves [mine]. If the follower is retired, nobody waits for
         the outcome, and [answer] drops it. *)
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
          (* An exception that [Lwt.Exception_filter] lets through ends the
             loop of the target. [answer] must be called before raising it
             again, or the follower would wait forever. *)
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
          (* [Lwt.on_any] raises [Lwt.Domain_crossing] if [start] returned a
             pending promise of another domain. The handler below calls
             [settle], which removes the entry and rejects the promise of the
             follower. Without it, the entry would leak, and the follower
             would wait forever. *)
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
          (* [send] posted [run] before it posts [withdraw], and the inbox is
             first-in, first-out. The target thus runs [withdraw] after [run],
             and [withdraw] finds the entry that [run] added, if any. *)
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
  (* [p] is already resolved. It has no owner, and any domain can read it. *)
  | None -> p
  | Some owner ->
      if owner = Lwt_dls.self_token ()
      then
        (* [p] belongs to the calling domain. Following [p] would only add a
           round trip, so [adopt] returns [p] unchanged. *)
        p
      else
        (* Canceling the returned promise does not cancel [p], which belongs
           to another domain. The callback that [follow] attaches to [p] stays
           until [p] is resolved, as with any [Lwt.on_any]. *)
        follow ~send:(post_to_domain (owner :> int)) ~cancel:false (fun () -> p)

let call loop f =
  follow ~send:(post loop) ~cancel:true (fun () -> Lwt.apply f ())

(* [post_job] keeps [post] reachable inside [Loop], where [Loop.post] shadows
   it. *)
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

  (* [spawn ()] starts a domain, which creates its loop handle and passes it to
     the caller. The caller waits for the handle on a condition variable. The
     domain then runs its loop until [stop] is called. *)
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
            (* The outcome of the loop goes to [done_], and is not raised out of
               the domain. An exception raised out of the domain would be
               raised again by [Domain.join], in the thread that joins the
               domain. [done_] also lets [await_and_join] wait for the end of
               the loop before it uses an [Lwt_preemptive] thread. *)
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

  (* [stop s] posts the stop request to the inbox of the loop, after the jobs
     posted before it. It then waits for the loop to end, and joins the domain
     (see [await_and_join]). *)
  let stop s = s.stop_loop ()

  let with_loop f =
    let s = spawn () in
    Lwt.finalize (fun () -> f (handle s)) (fun () -> Lwt.no_cancel (stop s))
end

(* +-----------------------------------------------------------------+
   | Mutual exclusion, conditions, counting                          |
   +-----------------------------------------------------------------+ *)

(* [Mutex], [Semaphore] and [Condition] keep their state under a
   [Stdlib.Mutex], and their waiters in a queue.

   A waiter may be canceled after it was served. What the waiter was served
   then goes back through the [on_dead] argument of [wake_with], which is the
   release function: [Mutex.hand_over], [Semaphore.release] or
   [Condition.signal]. The release function serves the next waiter. Each call
   of the release function pops a waiter from the queue, so a chain of such
   calls ends. *)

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

  (* [hand_over t] passes the lock to the next live waiter, or frees the lock
     if no waiter is live. It is also the [on_dead] of a served waiter that
     turns out to be canceled. *)
  let rec hand_over t =
    Stdlib.Mutex.lock t.guard;
    match waiters_pop t.waiters with
    | None ->
        t.held <- false;
        Stdlib.Mutex.unlock t.guard
    | Some w ->
        (* The lock passes to [w] without being freed, so that no other loop
           can take it first. *)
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

  (* [lock t] allocates nothing when the lock is free. Otherwise, it releases
     [t.guard], creates a waiter (see [new_waiter]), and tries again with the
     waiter. [Ivar.await], [Semaphore.acquire], [Channel.push], [Channel.take]
     and [Workers.q_push] have the same structure. *)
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

  (* A signal holds no resource. When no waiter is live, [signal] drops the
     value, as [Lwt_condition.signal] does. *)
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
        (* [wait] releases [mutex] while it waits, so that the loop that
           signals can take it. [wait] takes [mutex] again before
           returning. *)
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
      (* [takers] are the loops waiting to take an item. A taker receives
         [Some item], or [None] when the channel is closed. *)
    ; room : unit waiters
      (* [room] are the loops waiting for room to push an item. They receive
         no value. A woken pusher holds a reservation, and pushes again. *)
    ; mutable size : int
      (* [size] is the number of items in [items]. It is kept so that a push
         does not walk the lists with the lock held. *)
    ; mutable reserved : int
      (* [reserved] is the room reserved for the woken pushers that have not
         pushed again yet. A new pusher counts this room as taken, so that it
         cannot overtake a woken pusher. A canceled pusher gives its
         reservation back. *)
    ; mutable closed : bool
    ; mutable orphan : ('a -> unit) option
      (* [orphan] is [None] until [kill] sets it, when the loop of a service
         died. The [orphan] function then receives the items given back to
         the channel, since nobody will take them. *)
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

  (* [deposit t v] takes back the item [v] from a taker that could not take it
     (see [wake_with]). It hands [v] to the next waiting taker, or to [orphan]
     after [kill]. Otherwise, it stores [v] at the front of the channel, so
     that the order of the items is kept. *)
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

  (* [reserve_locked t] reserves room for the first waiting pusher, if there is
     room, and returns this pusher. It is called in the critical section that
     freed room or added a taker.

     An item given back can make the channel exceed its capacity, so freeing
     room does not always leave room. In a rendezvous channel
     ([capacity = 0]), [reserve_locked] reserves room for a pusher when no
     item is buffered and more takers are waiting than pushers hold a
     reservation. *)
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

  (* [free_taker_locked t] returns a taker that can receive an item at once. In
     a rendezvous channel, [reserved] of the takers are kept for the woken
     pushers. [free_taker_locked] then returns a taker only when more takers
     are waiting, so that a new pusher does not overtake a woken pusher. *)
  let free_taker_locked t =
    if t.capacity = 0 && t.reserved >= t.takers.live
    then None
    else waiters_pop t.takers

  let rec wake_reserved t = function
    | None -> ()
    | Some w -> wake w () ~on_dead:(fun () -> release_reservation t)

  (* [release_reservation t] runs when a pusher is canceled after it was
     served. The room reserved for this pusher goes to the next pusher, or
     becomes free. *)
  and release_reservation t =
    Stdlib.Mutex.lock t.guard;
    t.reserved <- t.reserved - 1;
    let next = reserve_locked t in
    Stdlib.Mutex.unlock t.guard;
    wake_reserved t next

  (* [push_reserved t v] is the second attempt of a woken pusher, which holds a
     reservation. *)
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
          (* A taker is waiting, and [v] goes directly to it. The reserved
             room is not used, and goes to the next pusher. *)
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
            (* The taker that this pusher was woken for has been canceled
               meanwhile. The pusher waits again. *)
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
            (* A taker is waiting, and [v] goes directly to it, without being
               buffered. *)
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
              (* The channel is full, counting the reservations. The pusher
                 waits for room, which will be reserved for it, and then
                 pushes again. The pusher keeps [v] meanwhile, so canceling
                 the push loses nothing. *)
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
          (* Taking [v] freed room for a waiting pusher. *)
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

  (* [close_locked t] returns the waiters to wake up, which the caller wakes up
     once the lock is released. *)
  let close_locked t =
    if t.closed
    then ([], []), ([], [])
    else begin
      t.closed <- true;
      waiters_take_all t.takers, waiters_take_all t.room
    end

  (* [wake_closed] wakes up the waiters of a closed channel. The takers receive
     [None], the end of the channel. The pushers are rejected with [Closed],
     since pushing to a closed channel fails. *)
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

  (* [kill t orphan] runs when the loop of a service died. With the lock held,
     it sets [t.orphan], takes the items out of the channel, and closes the
     channel. No item is then stored in the channel after [kill]: [deposit]
     hands the items given back later to [orphan]. Once the lock is released,
     [kill] hands the items it took to [orphan]. *)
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

(* [handle_closed p] turns a rejection of [p] with [Channel.Closed] into a
   rejection with [Stopped]. A push to the queue of a service or of [Workers]
   fails with [Channel.Closed] when the service or the workers were stopped or
   died. The call then did not run. The exception of a death only goes to the
   calls that were running, and to [stop]. *)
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
        (* [drained] is [true] once [serve] has emptied the channel normally,
           before [dispose] runs. An exception raised after that comes from
           [dispose]. This exception fails [stop], but it is not a death of
           the service. *)
        let drained = ref false in
        (* [in_flight] holds the replies of the requests being served. These
           requests are no longer in the channel, so a death of the service
           finds their replies here to reject them. Only the domain of the
           service accesses this table. *)
        let in_flight : (int, 'res Ivar.t) Hashtbl.t =
          Hashtbl.create max_concurrency
        in
        let next_id = ref 0 in
        let serve handle =
          let rec worker () =
            Lwt.bind (Channel.take requests) (function
              | None -> Lwt.return_unit
              | Some r when Option.is_some (Atomic.get death) ->
                  (* After a death, an exit hook may run the loop again, and
                     take [r]. The handler is not run, and [r] gets
                     [Stopped]. *)
                  ignore (Ivar.try_reject r.reply Stopped);
                  Lwt.return_unit
              | Some r when Atomic.get r.canceled -> worker ()
              | Some r ->
                  let id = !next_id in
                  incr next_id;
                  Hashtbl.replace in_flight id r.reply;
                  (* If the service died meanwhile, the reply is already
                     rejected, and [Ivar.try_resolve] does nothing. *)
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
                  (* [dispose] is not called after a death. An exit hook may
                     run the loop again on this domain, and end [serve], but
                     the state belongs to a dead service. *)
                  Lwt.return_unit
            in
            Lwt.bind
              (Lwt.catch
                 (fun () -> serve (handler state))
                 (fun exn -> Lwt.bind (run_dispose ()) (fun () -> Lwt.fail exn)))
              run_dispose)
        in
        (* [init] runs on the domain of the service, so that the resources it
           creates belong to the loop of the service. *)
        match Lwt_main.run (run_service ()) with
        | () ->
            (* [stopped] is resolved before the domain exits. [stop] waits
               for [stopped] before it joins the domain, so that the join only
               takes a system thread while the domain terminates (see
               [await_and_join]). *)
            Ivar.resolve stopped ()
        | exception exn ->
            (* [Lwt_main.run] raised: [init] or [dispose] failed, or the loop
               raised an exception that it does not catch. This is a death of
               the service, unless [dispose] failed after [serve] emptied the
               channel ([drained] is then [true]). In both cases, every call
               left is rejected:
               - the calls being served get the exception;
               - the calls that did not run get [Stopped]. These are the calls
                 still in the channel, and the calls handed to this loop that
                 it did not take. These calls come back to the channel later,
                 and [Channel.deposit] hands them to the [orphan] function of
                 [Channel.kill].
               Rejecting them does not need this loop, which may never run
               again. *)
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

(* [Workers] runs jobs on worker domains, which take them from one bounded
   queue. The worker domains run no Lwt loop. When the queue is full, the
   callers wait in [room]. When the queue is empty, the worker domains wait on
   [not_empty].

   With a runner (the [run] argument of [create]), there is no worker domain:
   the program provides the threads that run the jobs. *)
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
      (* [runner] is the [run] argument of [create]. When [runner] is
         [Some run], [q_submit] gives [run] one task for each job pushed, and
         these tasks take the jobs, instead of worker domains. The fields below
         only matter in this case. *)
    ; mutable calls : int
      (* [calls] is the number of calls of [runner] that have not returned
         yet, including the calls that [q_submit] is about to make. *)
    ; mutable running : int
      (* [running] is the number of jobs that a task has taken and not
         finished yet. *)
    ; mutable failure : exn option
      (* [failure] is the first exception that [q_record_failure_locked]
         recorded. [stop] fails with it. *)
    ; idle : unit Ivar.t
      (* [idle] is resolved once the queue is closed, with no job queued or
         running, and no call of [runner] pending. *)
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

  (* [q_settle_idle q idle] resolves [q.idle] when [idle] is [true]. Resolving
     [q.idle] wakes up its waiters, so [q_settle_idle] runs once the lock is
     released. *)
  let q_settle_idle q idle = if idle then ignore (Ivar.try_resolve q.idle ())

  (* [q_close_locked q] closes [q], and returns the waiters of [q.room]. Once
     the lock is released, [q_wake_closed_room] rejects them. *)
  let q_close_locked q =
    if q.closed
    then [], []
    else begin
      q.closed <- true;
      Stdlib.Condition.broadcast q.not_empty;
      waiters_take_all q.room
    end

  (* [q_enqueue_locked q job] pushes [job] into [q]. With a runner, it also
     counts in [calls] the call of [runner] that [q_submit] makes for [job]
     once the lock is released. *)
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

  (* [q_take_now q] takes a job without waiting. It is only used with a
     runner: the task that calls it was given to the runner when a job was
     pushed. *)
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

  (* [q_task q started raised ()] is the task given to the runner. It runs one
     job of the queue. One task is given to the runner for each job pushed, so
     each job is taken by one task, though not always by the task given when
     the job was pushed.

     When the job raises an exception that [Lwt.Exception_filter] lets
     through, [q_task] records it for [stop], and raises it again for the
     runner to handle. [raised] keeps the exception, so that [q_submit]
     recognizes it if the runner raises it in turn.

     [q_task] wakes up the next caller waiting for room. If this fails (its
     loop could not be notified), [q_task] still runs the job it took: nobody
     else would answer it. *)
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

  (* [q_returned q job outcome] runs when the call of [runner] for [job]
     returns.

     If the runner refused the task for [job] (because it was shut down, for
     example), one job of the queue will never be taken. [q_returned] picks
     [job] if it is still in the queue. Otherwise, another task took [job],
     and [q_returned] picks the oldest job of the queue. [q_returned] rejects
     the job it picked with [Stopped], and closes the queue, as when the last
     worker domain dies.

     Removing [job] from the queue takes linear time, at most [capacity]
     steps, on a rare path. *)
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

  (* [q_submit q job] gives a task to the runner, once [job] has been pushed
     with [q_enqueue_locked]. It is called with no lock held, since the runner
     may run the task at once, on this thread.

     If the runner raises before the task starts, it refused the task. If it
     raises after, [q_returned] records the exception for [stop], unless it is
     the exception that the task raised, which [q_task] already recorded. *)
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

  (* [q_take_blocking q] waits for a job. It returns the job, with the waiter
     of [q.room], if any, for which it reserved the room that the job freed.
     It returns [None] once [q] is closed and empty. The worker wakes up the
     waiter itself, since the job must run even if waking up the waiter
     fails. *)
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

  (* [q_kill q] runs when the last worker died. It closes [q], and rejects the
     jobs still in [q] with [Stopped], since they did not run. *)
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

  (* [worker jobs alive done_ ()] is the main function of a worker domain.

     The [run] function of a job raises the exceptions that
     [Lwt.Exception_filter] lets through. Such an exception ends the worker.
     [worker] rejects [done_] with it, so that [stop] fails with it. When the
     last worker ends this way, [q_kill] rejects the jobs left in the queue,
     and the later calls, with [Stopped], instead of letting them wait
     forever.

     If waking up the next caller waiting for room fails (its loop could not be
     notified), the worker still runs the job it took, since nobody else would
     answer it. The exception then ends the worker in the same way. *)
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
       (* A domain could not be spawned. The queue is closed and the domains
          already spawned are joined, so that none of them waits for work
          forever. *)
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
    (* [run] runs on a worker. It passes the result to the calling loop through
       [result]. *)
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
