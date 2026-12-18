(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(** Communication between Lwt loops running on different domains.

    A pending Lwt promise belongs to the loop that created it. Using it from
    another domain raises {!Lwt.Domain_crossing}. This keeps loops on
    different domains safe, but they need another way to talk to each other.
    This module gives one.

    {2 How it works}

    Every function here that waits returns a normal local promise, resolved
    by the calling loop. Only data goes to another domain, with the wake-up
    that carries it. This data can be a function, as with {!Loop.post}. Code
    that uses a shared value looks like normal Lwt code. Only the type of the
    value, such as {!Mutex.t}, shows that it is shared.

    The functions that wait need a loop on the calling domain, to resolve
    their promise. Each value also has functions that do not wait, such as
    {!Ivar.resolve}, {!Mutex.try_lock} or {!Channel.try_push}. A domain
    without a loop can use those. They can be called from any thread. A
    waiter of the calling domain is resolved at once if the caller is the
    thread that created the waiter, and that thread runs the loop of the
    domain, or no loop runs there. In the second case, the caller should be
    the only thread that uses Lwt on that domain. Otherwise, the waiter is
    woken through the inbox of its loop.

    They cannot be called from a signal handler or a finaliser ([Gc.finalise]
    and the like): these values are guarded by [Stdlib.Mutex], and a handler
    or finaliser that runs while its thread is inside one of these functions
    would lock that mutex a second time. React to a signal with
    {!Lwt_unix.on_signal} instead, which runs the handler from the loop.

    A domain without a loop can still call a {!Service} or {!Workers}, and
    wait for the answer with {!Lwt_main.run}, which runs a loop for that
    time.

    {2 What this module does not do}

    It does not make Lwt's containers safe across domains. {!Lwt_stream},
    {!Lwt_pool}, {!Lwt_mvar} and the others still belong to one domain. A
    pool of Lwt resources cannot be shared, because a connection belongs to
    the loop that opened it. Give each loop its own pool, and use a
    {!Semaphore} to limit the total.

    {2 What can go to another domain}

    Plain data can go to another domain. A resource that is not an Lwt value
    can go too, if you stop using it. Lwt values cannot.

    So send strings, records, immutable structures, or a resource that you no
    longer use. Do not send a promise, an {!Lwt_io.channel}, an
    {!Lwt_unix.file_descr}, an {!Lwt_mutex.t}, an {!Lwt_stream.t} or an
    {!Lwt_pool.t}. Each of them belongs to the loop that made it, and using it
    on another domain raises {!Lwt.Domain_crossing}. For a promise created by
    code that you cannot change, use {!adopt}.

    The types do not check this. The ownership check does, at run time.

    {2 Examples}

    The simplest design is one domain per core, each with its own listening
    socket and its own loop. It needs no communication at all, and it is
    probably the first design to try. Here, [serve] stands for a function of
    your own that opens a socket and serves it:

    {[
      let main () =
        let rec run n =
          if n = 0 then serve ()
          else
            Lwt_multicore.Loop.with_loop (fun loop ->
                Lwt.join [Lwt_multicore.Loop.call loop serve; run (n - 1)])
        in
        Lwt_main.run (run (Domain.recommended_domain_count () - 1))
    ]}

    When work has to move between domains, the code looks like this
    ([open_db], [close_db], [Db.find], [parse], [respond] and [hash] stand for
    code of your own, and [serve] now takes the request handler):

    {[
      open Lwt.Syntax

      (* A request handler. It runs on the loop that accepted the request,
         and looks like normal Lwt code. *)
      let handle db workers request =
        let* key = parse request in
        let* value = Lwt_multicore.Service.call db key in
        let* digest = Lwt_multicore.Workers.detach workers hash value in
        respond digest

      let main () =
        Lwt_main.run
          ((* Domains for the expensive part. *)
           Lwt_multicore.Workers.with_workers @@ fun workers ->
           (* One domain owns a database connection, which it opens and
              closes itself. The other domains send it requests. *)
           Lwt_multicore.Service.with_service ~init:open_db ~dispose:close_db
             (fun conn key -> Db.find conn key)
           @@ fun db -> serve (handle db workers))
    ]}

    All the promises in this code are local. Only a key, a value, a digest
    and the function [hash] go to another domain.

    Do not open this module: its [Mutex], [Condition] and [Semaphore] would
    hide the modules of the same names in [Stdlib]. Use a short alias, such as
    [module M = Lwt_multicore], instead. *)

(** {2 Loops} *)

exception Loop_retired
(** The loop at the other end, or the calling loop, is retired, so nobody will
    run the work or resolve the promise. {!Loop.self} and {!Loop.post} raise
    it. Every function of this module that would have to wait on a retired
    loop rejects its promise with it.

    A loop is retired when its domain exits, after the exit hooks of the loop
    have run. The loop of the main domain is never retired.

    A domain whose first use of Lwt is in a [Domain.at_exit] callback gets a
    loop that is never retired: OCaml does not run the exit callbacks
    registered while the domain exits, and the retirement is one of them.
    Work posted to that loop later is accepted and never runs, and a resource
    given to one of its waiters stays there. Use Lwt on the domain before it
    exits, for instance with {!Loop.self}.

    A loop can still run after it is retired, in a [Domain.at_exit] callback,
    but other domains cannot reach it. So a wait started there fails with this
    exception, instead of waiting forever (an operation satisfied at once,
    such as locking a free mutex or awaiting an already-resolved {!Ivar.t},
    still succeeds). A wait started before the retirement is not affected: it
    stays pending if what it waits for is given to the retired loop. *)

module Loop : sig
  type t
  (** A handle on a running Lwt loop. Other domains use it to send work to that
      loop. It is plain data, so you can pass it to another domain. *)

  type spawned
  (** A loop spawned with {!spawn}. Only spawned loops can be stopped with
      {!stop}. Use {!handle} to obtain its {!t}. *)

  val self : unit -> t
  (** [self ()] is a handle on the loop of the calling domain. The first call
      creates the inbox of the loop and the notification that empties it. When
      a program links this module, {!Lwt_main.run} calls [self] as it starts,
      so that the promises of the loop can be adopted. A domain that never
      runs a loop, and never waits for a value of this module, pays
      nothing.

      @raise Loop_retired if the loop of the calling domain is already
      retired. *)

  val equal : t -> t -> bool
  (** Whether two handles refer to the same loop. Use this instead of [=],
      which fails on the functions inside a handle. *)

  val is_current : t -> bool
  (** Whether the handle refers to the loop of the calling domain. Does not
      create a loop on a domain that has none. *)

  val is_retired : t -> bool
  (** Whether the loop has been retired. A snapshot. *)

  val spawn : unit -> spawned
  (** [spawn ()] spawns a domain that runs a loop until {!stop}. Use {!handle}
      to get its {!t} and send it work with {!post} and {!call}.

      @raise Failure if the domain cannot be spawned, as [Domain.spawn]
      does. *)

  val handle : spawned -> t
  (** The handle of a spawned loop, to pass to {!post} and {!call}. *)

  val stop : spawned -> unit Lwt.t
  (** [stop s] stops a loop made by {!spawn}, and waits for its domain to
      terminate. The work posted to it before [stop] runs first. Then
      {!Lwt_main.run} returns on that domain, its exit hooks run, and the loop
      is retired. Promises that callers still follow on it, with {!call}, are
      rejected with {!Loop_retired}. The domain is joined from a system
      thread once its loop has ended, so the calling loop keeps running
      meanwhile.

      If the loop died of an exception that it does not catch, the promise is
      rejected with that exception. Canceling the promise does not stop the
      shutdown; a later [stop] waits for it and joins its domain. Stopping a
      loop again does nothing more.

      A loop can stop itself: [stop] called from that loop ends it, but does
      not join its domain, which a thread of that domain cannot do. The
      promise is then resolved on that domain once its {!Lwt_main.run} has
      returned, before the exit hooks run, and its callbacks run there and
      then. A {!call} that waits for it is answered. A later [stop] from
      another domain joins the domain. *)

  val with_loop : (t -> 'a Lwt.t) -> 'a Lwt.t
  (** [with_loop f] spawns a loop, passes its handle to [f], and stops and
      joins it once [f] finishes, whether [f] succeeds, fails or is canceled.

      @raise Failure if the domain cannot be spawned, as [Domain.spawn]
      does. *)

  val post : t -> (unit -> unit) -> unit
  (** [post loop f] sends [f] to [loop] and wakes it up. [f] runs on the
      domain of that loop, at its next iteration, with no lock held. It can do
      anything that an Lwt callback can do, for example resolve promises of
      that loop. If [f] raises an exception, the exception goes to
      {!Lwt.async_exception_hook}, as for any callback, and the work sent after
      [f] still runs. But an exception that {!Lwt.Exception_filter} does not
      handle (by default, a runtime exception such as [Stack_overflow])
      escapes from [Lwt_main.run], which cannot be called again on that
      domain. The work sent after [f] then runs only if the loop runs again
      for the exit hooks of that domain (see {!Lwt_main.at_exit}).

      [f] runs inside the notification handler of the loop, where
      [Lwt_direct.await] is not allowed. If [f] needs to wait, it should start
      a promise and return.

      [post] can be called from any domain and any thread, even a thread that
      does not run Lwt. It returns no result, and the work is dropped if
      [loop] is retired before it runs. Use {!call} when the outcome matters.

      After {!Lwt_unix.fork}, the work posted before the fork runs in both
      processes.

      @raise Loop_retired if [loop] is already retired. *)

  val try_post : t -> (unit -> unit) -> bool
  (** Like {!post}, but returns [false] instead of raising {!Loop_retired}
      if [loop] is already retired. *)

  val call : t -> (unit -> 'a Lwt.t) -> 'a Lwt.t
  (** [call loop f] runs [f ()] on [loop], as {!post} does, and gives back the
      outcome of the promise it returns, as a local promise. An exception
      raised by [f] becomes a rejection, as with {!Lwt.apply}. If [f] raises
      an exception that ends the loop, the call is rejected with it first.
      The promise of [f] stays on [loop]. Only its outcome crosses domains, so
      it must be plain data, as for a {!Ivar.t}.

      Canceling the local promise cancels the promise of [f] on [loop], as
      {!Lwt.cancel} does. If other code also uses that promise, wrap it in
      {!Lwt.protected}. If the local promise is canceled before [f] runs, [f]
      does not run.

      The local promise is rejected with {!Loop_retired} if [loop] is
      retired before [f] runs, or before the promise of [f] is resolved, and
      also if the loop of the calling domain is retired. [loop] must run for
      [f] to run. A call to the loop of the main domain after its last
      {!Lwt_main.run} stays pending, since that loop is never retired. The
      calling loop must run too, to receive the answer.

      Call it from the thread that runs the loop of its domain, like the other
      Lwt functions. *)
end

(** {2 A value several loops can wait for} *)

module Ivar : sig
  type 'a t
  (** A value that is resolved once. Any domain can resolve it, and many loops
      can wait for it. Use it to get a result from another domain.

      The value goes to other domains, so it must be safe to share. Use plain
      values, immutable structures, or values that you stop using. Do not send
      a mutable structure that you still use, an Lwt promise, or a value that
      belongs to one domain ({!Lwt_io.channel}, {!Lwt_unix.file_descr},
      {!Lwt_mutex.t} and the others). These belong to the loop that made them.
      The type does not prevent it. *)

  val create : unit -> 'a t
  (** [create ()] is a new value, not resolved yet. *)

  val of_value : 'a -> 'a t
  (** [of_value v] is a value already fulfilled with [v]. *)

  val await : 'a t -> 'a Lwt.t
  (** [await t] is a normal local promise of the calling loop. It is fulfilled
      when [t] is fulfilled, and rejected when [t] is rejected. Several loops
      can wait for the same [t]. Each one gets its own promise, resolved on its
      own domain.

      Canceling this promise rejects it with {!Lwt.Canceled}. It does not
      resolve [t], and the other waiters keep waiting. *)

  val resolve : 'a t -> 'a -> unit
  (** [resolve t v] fulfills [t], and wakes every loop waiting for it, each on
      its own domain.

      If the calling loop is itself waiting, its promise is resolved on this
      loop with {!Lwt.wakeup_later}. Other loops are woken through their
      inbox, and see it at their next iteration. A waiter whose domain has
      terminated is skipped.

      @raise Invalid_argument if [t] is already resolved, as {!Lwt.wakeup_later}
      does. *)

  val reject : 'a t -> exn -> unit
  (** Like {!resolve}, with a rejection.

      @raise Invalid_argument if [t] is already resolved. *)

  val try_resolve : 'a t -> 'a -> bool
  (** Like {!resolve}, but returns [false] instead of raising if [t] is already
      resolved. Use it when several domains may race to resolve [t]: the first
      one wins. *)

  val try_reject : 'a t -> exn -> bool
  (** Like {!reject}, but returns [false] instead of raising if [t] is already
      resolved. *)

  val peek : 'a t -> ('a, exn) result option
  (** [peek t] is the outcome of [t] if it is resolved, and [None] otherwise.
      Unlike {!await}, it does not wait, and needs no loop. Once it is [Some],
      it stays so. *)
end

(** {2 Adopting a foreign promise} *)

val adopt : 'a Lwt.t -> 'a Lwt.t
(** [adopt p] is a local promise that follows [p], which may belong to another
    domain. You can then use {!Lwt.bind} on it as usual.

    Use it for a promise that another domain created, in code that you cannot
    change, for example a library that created it on the domain that
    initialized it. Waiting for such a promise directly raises
    {!Lwt.Domain_crossing}, since adding a callback to a pending promise of
    another domain would break the list of callbacks of its owner.

    [adopt] asks the owner domain to add the callback, and sends the result
    back as data. So it costs one round trip, and the owner domain must run
    its loop. While it does not, the promise stays pending.

    [adopt] needs no setup. When a program uses this module, {!Lwt_main.run}
    registers the loop it starts. A request for a domain whose loop has not
    started yet waits for that loop. If the owner domain never runs a loop,
    the promise stays pending forever. It also stays pending if the owner is
    the main domain and has finished its last {!Lwt_main.run}, since the loop
    of the main domain is never retired. A domain that has not called
    {!Lwt_main.run} yet registers when it calls {!Loop.self}.

    The promise is rejected with {!Loop_retired} if the domain that owns
    [p] ran a loop and has terminated, before or after the call, or if the
    loop of the calling domain is retired.

    Canceling the local promise does not cancel [p]. If the owner had already
    added the callback, the callback stays on [p] until [p] is resolved.

    Returns [p] itself when it is already resolved, or already ours. Like the
    other Lwt functions, call it from the thread that runs the loop of its
    domain. *)

(** {2 Mutual exclusion, conditions, counting}

    These are shared versions of {!Lwt_mutex}, {!Lwt_condition} and a
    counting semaphore. Their functions return normal local promises.

    Use them only for what is shared between domains. For the rest, use
    {!Lwt_mutex} and the others. They are cheaper, and the ownership check
    makes sure that they stay on their domain.

    A resource given to a waiter whose loop is retired before it takes it is
    given back. It goes to the next waiter, or back to the mutex or the
    semaphore if nobody waits.

    A resource given to a waiter whose loop is alive but not running waits
    for that loop to run again, as the work posted to it does. The loop of the
    main domain is never retired, so a wait that it leaves pending when its
    last {!Lwt_main.run} returns keeps what it is given: for example, an
    [Lwt.async] task still waiting for a mutex when the main promise is
    resolved. The other domains then wait for that mutex forever, and joining
    them hangs. Cancel such waits before leaving the loop for good. Canceling
    a wait whose promise is still pending gives back what was given to it,
    even when no loop runs. The same holds for the items of a {!Channel}. *)

module Mutex : sig
  type t
  (** A mutex that several loops can use. An {!Lwt_mutex.t} belongs to one
      loop and refuses the others. This one can be shared.

      If a domain terminates while its loop holds the mutex, the mutex stays
      locked. Use {!with_lock}, and do not let a domain terminate while it
      holds the lock.

      For a critical section that does not wait for a promise, a
      [Stdlib.Mutex] is cheaper, and correct across domains. This one is for
      sections that wait. *)

  val create : unit -> t

  val lock : t -> unit Lwt.t
  (** Waits until the mutex is free, and takes it. The promise is local and
      can be canceled. Canceling it removes the request. If the mutex was
      already given to this call, while the promise is still pending, it goes
      to the next waiter, or is unlocked if there is none, so it is not lost.

      Once the promise is resolved, canceling it does nothing, as for any
      promise: the caller holds the mutex. A request is resolved at once when
      the mutex is free, and when its own loop unlocks it. So, as with
      {!Lwt_mutex}, [Lwt.pick] over requests for several mutexes can leave
      the mutex of a loser locked, if two requests are resolved before [pick]
      cancels the losers: look at the state of each request after [pick] to
      unlock it. A mutex unlocked by another domain is given to the loop at
      its next iteration, one request at a time, so the cancellation by
      [pick] comes first, and the mutex goes on. *)

  val try_lock : t -> bool
  (** Takes the mutex if it is free, and returns [true]. Returns [false] at
      once if it is not. It does not wait, and needs no loop. *)

  val unlock : t -> unit
  (** Unlocks the mutex. If loops are waiting, the mutex goes directly to the
      first one, so that nobody else can take it first. Does nothing if the
      mutex is not locked. It can be called from any domain, not only from
      the one that locked it. As with {!Lwt_mutex}, the caller must unlock
      only a mutex that it holds. *)

  val with_lock : t -> (unit -> 'a Lwt.t) -> 'a Lwt.t
  (** [with_lock t f] locks, runs [f], and unlocks whatever [f] does, including
      raising or being canceled. *)

  val is_locked : t -> bool
  (** A snapshot, which may be out of date. Use it for reporting, not for
      decisions. *)

  val is_empty : t -> bool
  (** Whether no loop is waiting for the mutex, as {!Lwt_mutex.is_empty}. A
      snapshot. *)
end

module Semaphore : sig
  type t
  (** A counting semaphore. Use it to limit a global resource across loops:
      give each loop its own pool of connections, and use one shared
      semaphore to limit the total. *)

  val create : int -> t
  (** [create n] starts with [n] units available.

      @raise Invalid_argument if [n] is negative. *)

  val available : t -> int
  (** A snapshot. *)

  val acquire : t -> unit Lwt.t
  (** Takes one unit, and waits if none is free. It can be canceled. As with
      {!Mutex.lock}, a unit already given to a waiter canceled while its
      promise is still pending is not lost, and a resolved promise holds its
      unit even if it is canceled. *)

  val try_acquire : t -> bool
  (** Takes one unit if one is free, and returns [true]. Returns [false] at
      once otherwise. It does not wait, and needs no loop. *)

  val release : t -> unit
  (** Returns one unit, handing it to the first waiting loop if there is one. *)

  val with_acquire : t -> (unit -> 'a Lwt.t) -> 'a Lwt.t
  (** [with_acquire t f] takes one unit, runs [f], and always gives the unit
      back. *)
end

module Condition : sig
  type 'a t
  (** A condition variable carrying a value, as {!Lwt_condition} does. *)

  val create : unit -> 'a t

  val wait : mutex:Mutex.t -> 'a t -> 'a Lwt.t
  (** Waits for a signal. [mutex] must be locked by the caller. It is unlocked
      while waiting, and locked again before the promise is resolved (even if
      the wait is canceled or woken by {!broadcast_exn}).

      Check the condition and call [wait] under the same mutex, and signal
      under it too. Unlike in {!Lwt_condition}, the mutex is mandatory:
      another domain runs at the same time, so a signal sent between the check
      and the wait would otherwise be lost. *)

  val signal : 'a t -> 'a -> unit
  (** Wakes one waiting loop, if any. If the wait of that loop was canceled
      meanwhile, the signal goes to the next one. A value nobody is waiting
      for is dropped, as in {!Lwt_condition}. *)

  val broadcast : 'a t -> 'a -> unit
  (** Wakes every waiting loop, each on its own domain. *)

  val broadcast_exn : 'a t -> exn -> unit
  (** Wakes every waiting loop with a rejection, each on its own domain. *)
end

(** {2 A channel between loops} *)

module Channel : sig
  (** A bounded channel between loops: many producers, many consumers, with
      back-pressure. Use it to send work and data to another domain. Unlike
      {!Lwt_stream}, it is not a sequence with combinators. [take] is the
      counterpart of {!Lwt_stream.get}. To use the combinators of
      {!Lwt_stream} on one domain, make a stream from it:
      [Lwt_stream.from (fun () -> Channel.take ch)]. *)

  exception Closed
  (** {!push} rejects its promise with it when the channel is closed.
      Producers that were waiting for room when the channel was closed are
      rejected with it too. *)

  type 'a t

  val create : capacity:int -> 'a t
  (** [create ~capacity] is an empty channel that holds at most [capacity]
      items. When it is full, producers wait. [capacity] must be at least 0:
      this module has no unbounded channel. With [capacity = 0] (rendezvous),
      there is no buffer: {!push} waits until a consumer is ready to take the
      item.

      If an item was given to a consumer whose promise was then canceled, or
      whose loop was retired before it took the item, the item goes back to
      the front of the channel, even if the channel is full. The channel can
      then hold more than [capacity] items for a while.

      @raise Invalid_argument if [capacity] is negative. *)

  val push : 'a t -> 'a -> unit Lwt.t
  (** Adds an item. Waits while the channel is full (or, for [capacity = 0],
      until a consumer waits to take it), which is the back-pressure.

      Waiting producers get room in the order in which they started to wait.
      Free room is kept for the first one, even if its loop has not run yet,
      so a newcomer cannot take it first. The item goes in when the producer
      uses that room, on its own loop. So items from different producers may
      not be exactly in the order in which the producers started to wait.
      With [capacity = 0], the room is a waiting consumer: if that consumer is
      canceled before the producer uses it, the producer waits again, behind
      the producers that are already waiting.

      Canceling the wait is safe, since the producer has not given anything
      yet. If room was already kept for it, that room goes to the next
      producer, or becomes free if there is none.

      The promise is rejected with {!Closed} if the channel is closed. *)

  val try_push : 'a t -> 'a -> [`Ok | `Full | `Closed]
  (** Adds an item if there is room (or a waiting consumer, including when
      [capacity = 0]), and returns [`Ok]. Returns [`Full] at once if the
      channel is full, and [`Closed] if it is closed. It does not wait, never
      raises, and needs no loop. *)

  val take : 'a t -> 'a option Lwt.t
  (** Takes the next item, and waits if there is none. [None] means that the
      channel is closed and empty, so a consumer does not wait forever.

      Canceling is safe while the promise is pending. If an item was already
      given to this consumer, it goes back to the front of the channel.

      Once the promise is resolved, canceling it does nothing, as for any
      promise: the item is the caller's. A [take] is resolved at once when the
      channel has an item, and when its own loop pushes one. So, as with
      {!Lwt_mvar.take}, [Lwt.pick] over [take] on several channels loses an
      item when two takes are resolved before [pick] cancels the losers: look
      at the state of each [take] after [pick] to keep it. An item pushed by
      another domain is given to the loop at its next iteration, one take at
      a time, so the cancellation by [pick] comes first, and the item goes
      back to its channel. *)

  val try_take : 'a t -> [`Item of 'a | `Empty | `Closed]
  (** Takes the next buffered item if there is one, and returns [`Item v].
      Returns [`Empty] if the channel is open and empty (including a
      [capacity = 0] channel with waiting producers), and [`Closed] if it is
      closed and empty. It does not wait, never raises, and needs no loop. *)

  val close : 'a t -> unit
  (** Closes the channel. Waiting consumers get [None], waiting producers are
      rejected with {!Closed}, and items already in the channel are still
      there to be taken. Closing again does nothing.

      An item already handed to a consumer that has not taken it yet, because
      its loop has not run, can come back to the channel after [close], if
      that consumer is canceled or its loop is retired. A consumer that got
      [None] meanwhile does not see it. *)

  val length : 'a t -> int
  (** How many items are waiting. A snapshot. *)

  val is_closed : 'a t -> bool
  (** A snapshot. *)
end

(** {2 Services and workers} *)

exception Stopped
(** {!Service.call} and {!Workers.detach} reject their promise with it when the
    call did not run: the service or the workers were stopped, or died. *)

module Service : sig
  (** A domain that answers requests. One domain owns some state or
      resources, and other loops send it requests. It is built from a
      {!Channel} and an {!Ivar}.

      A service has one type of requests and one type of answers. Callers
      wait when it is busy. To run functions of any type on another loop, use
      {!Loop.spawn} and {!Loop.call}. The two differ:

      {ul
      {- a service has a bounded queue, and callers wait when it is full;
         the inbox of a loop has no bound;}
      {- a service owns state, made by [init] and released by [dispose];}
      {- {!stop} answers the calls already queued, while {!Loop.stop}
         rejects the calls still running with {!Loop_retired};}
      {- canceling {!Loop.call} cancels the promise of the function on the
         other loop, while canceling {!call} does not stop a handler that has
         started: a handler half run on the state of the service would leave
         it inconsistent.}} *)

  type ('req, 'res) t

  val create :
     ?capacity:int
    -> ?max_concurrency:int
    -> ?dispose:('state -> unit Lwt.t)
    -> init:(unit -> 'state Lwt.t)
    -> ('state -> 'req -> 'res Lwt.t)
    -> ('req, 'res) t
  (** [create ?capacity ?max_concurrency ?dispose ~init handler] spawns a
      domain that runs its own loop, runs [init ()] there to create the
      service's state, and answers requests with [handler state]. [init] runs
      on the domain of the service, so the Lwt values it makes, such as a
      connection or a channel, belong to the loop that uses them. [capacity]
      is the size of the request channel: a caller that sends too many
      requests waits. The default is 64.

      [max_concurrency] is the maximum number of requests the service's loop
      serves concurrently, 1 by default (strictly in order, one at a time).
      Values greater than 1 allow cooperative Lwt concurrency on the service's
      domain, for example when the service owns an {!Lwt_pool.t} of
      connections.

      When {!stop} finishes draining the channel and all in-flight requests,
      [dispose state] runs on the service's domain if given, before {!stop}
      resolves. If [dispose] fails, {!stop} is rejected with its exception.
      [dispose] does not run if [init] failed or if the loop died of an
      uncaught exception.

      If [init] fails, the service is dead from the start, as below.

      @raise Invalid_argument if [capacity] or [max_concurrency] is less than
      1.
      @raise Failure if the domain cannot be spawned. *)

  val call : ('req, 'res) t -> 'req -> 'res Lwt.t
  (** [call t req] sends [req] to the service and waits for the answer, as a
      local promise. An exception raised by the handler comes back as a
      rejection. Can be called from any domain.

      If the promise is canceled before the service starts serving [req]
      (whether waiting for room or still queued in the channel), the handler
      does not run for it. Once the handler has started, canceling the promise
      does not cancel the handler: it runs to completion and the answer is
      dropped.

      A call that did not run is rejected with {!Stopped}: after {!stop}, and
      if the service died, from [init] failing or from an exception that
      {!Lwt.Exception_filter} does not handle. The calls being served when the
      service died are rejected with that exception. *)

  val try_call : ('req, 'res) t -> 'req -> [`Ok of 'res Lwt.t | `Full | `Stopped]
  (** Like {!call}, but does not wait when the request channel is full. Returns
      [`Full] at once, to shed load, and [`Stopped] if the service is stopped
      or dead. Otherwise, the request is queued, and [`Ok p] holds the
      answer. *)

  val queue_length : ('req, 'res) t -> int
  (** How many requests are waiting in the channel. A snapshot. *)

  val is_stopped : ('req, 'res) t -> bool
  (** Whether the service's request channel is closed (stopped or dead). A
      snapshot. *)

  val stop : ('req, 'res) t -> unit Lwt.t
  (** Closes the request channel, waits until the service has served the
      requests it has, runs [dispose] if any, and joins its domain. Calls
      already in the channel are answered. Calls not in the channel yet,
      including calls waiting for room, are rejected with {!Stopped}.

      If [init] failed or the handler raised an exception that
      {!Lwt.Exception_filter} does not handle (by default, a runtime exception
      such as [Stack_overflow]), the service is dead. The calls being served
      are rejected with that exception, and so is this promise. The calls in
      the channel and later calls are rejected with {!Stopped}.

      [stop] waits for the requests being served. If the handler never
      finishes, [stop] waits forever and the domain is never joined. The
      domain is joined from a system thread once its loop has ended, so the
      calling loop keeps running meanwhile.

      Canceling the promise does not stop the shutdown, and the service still
      stops. A later [stop] waits for it, and joins its domain. Stopping again
      does nothing more.

      A handler can stop its own service, for example on a shutdown request,
      with [Lwt.async (fun () -> stop t)]. It must not wait for [stop], which
      waits for the requests in flight, its own included. If [dispose] fails,
      the rejection of [stop] then goes to {!Lwt.async_exception_hook}, which
      ends the program by default: catch it if that can happen. As with
      {!Loop.stop}, a [stop] called on the domain of the service does not
      join it, and a later [stop] from another domain does. *)

  val with_service :
     ?capacity:int
    -> ?max_concurrency:int
    -> ?dispose:('state -> unit Lwt.t)
    -> init:(unit -> 'state Lwt.t)
    -> ('state -> 'req -> 'res Lwt.t)
    -> (('req, 'res) t -> 'a Lwt.t)
    -> 'a Lwt.t
  (** [with_service ?capacity ?max_concurrency ?dispose ~init handler f]
      creates a service, passes it to [f], and stops and joins it once [f]
      finishes, whether [f] succeeds, fails or is canceled.

      @raise Invalid_argument as {!create} does.
      @raise Failure if the domain cannot be spawned. *)
end

module Workers : sig
  (** Runs CPU-bound work on other domains. Unlike {!Lwt_preemptive.detach},
      whose system thread shares the runtime lock of its domain, workers run
      the work in parallel with the calling domain. The workers take jobs from
      one shared bounded queue without running an Lwt loop of their own, so a
      free worker takes the next job.

      The work can also run on a pool that the program already has, such as
      one of Moonpool, instead of on domains of its own: see [run] in
      {!create}. *)

  type t

  val create :
     ?capacity:int
    -> ?domains:int
    -> ?run:((unit -> unit) -> unit)
    -> unit
    -> t
  (** [create ()] spawns [domains] worker domains. The default is one fewer
      than {!Domain.recommended_domain_count}, and at least 1, since the
      calling domain has work of its own. [capacity] is the number of jobs
      that can wait to start, 64 by default.

      This default suits a program with one Lwt loop. With several loops, or
      with services, give a smaller [domains]. Together, the loops, the
      services and the workers should not be more than
      [Domain.recommended_domain_count ()].

      [create ~run ()] spawns no domain, and runs the jobs on an existing pool
      instead. For each job that it queues, it calls [run task] once, where
      [task] takes the next queued job and runs it. With Moonpool, give
      [~run:(Moonpool.run_async pool)]. [run] is called from the domain that
      called {!detach}, maybe on its loop, so it must not block. It must run
      [task] once, on any domain or thread, now or later. If it runs [task]
      at once, [run] may be called again before it returns, from inside
      [task]: taking a job makes room for a caller waiting for it, whose job
      may then be queued at once. [task] does not wait for work, so it does
      not hold a thread of the pool. The pool decides how many jobs run at
      once. A thread of the pool that runs on the domain of an Lwt loop
      shares its runtime lock, so the jobs it runs delay that loop. With
      [run]:

      - If [f x] raises an exception that {!Lwt.Exception_filter} does not
        handle, [task] raises it again, after rejecting the call with it, so
        that the pool handles it, and {!stop} rejects with it. Later jobs
        still run. If [task] runs inside [run] (as with
        [Moonpool.Immediate_runner]), [run] may raise it again in turn: the
        call has been rejected already.
      - If [run] raises before [task] starts (for example because the pool
        was shut down), the workers are stopped: the call whose [task] was
        refused is rejected with {!Stopped}, and so are the callers waiting
        for room and later calls. The jobs already given to the pool still
        run, and {!stop} rejects with that exception. A [run] that hands
        [task] to another thread and then raises may do so before or after
        [task] starts.
      - If [run] raises after [task] started, {!stop} rejects with that
        exception, and nothing else changes.
      - A job whose [task] the pool drops without running it is never
        answered, and {!stop} waits for it forever.

      @raise Invalid_argument if [domains] is given and is not positive, if
      both [domains] and [run] are given, or if [capacity] is less than 1.
      @raise Failure if a domain cannot be spawned. *)

  val detach : t -> ('a -> 'b) -> 'a -> 'b Lwt.t
  (** [detach t f x] runs [f x] on one of the worker domains, or on the pool
      given as [run] to {!create}, and gives back the result as a local
      promise. An exception becomes a rejection. If [f x] raises an exception
      that {!Lwt.Exception_filter} does not handle (by default, a runtime
      exception such as [Stack_overflow]), the call is rejected with it. A
      worker domain then terminates, and if all workers have died, the calls
      still queued and later calls are rejected with {!Stopped}. With [run],
      later jobs still run: see {!create}.

      [f] runs on another domain, or wherever [run] runs it, so it must not
      use the promises, channels, mutexes or file descriptors of the caller.
      Give it data, and get data back. The ownership check refuses the rest.
      [f] is a plain function and cannot wait for a promise. For work that
      waits, use a {!Service}.

      If the promise is canceled before a worker starts running [f x] (whether
      waiting for room or still queued), [f] does not run. Once [f x] has
      started, canceling the promise does not stop it: it runs to the end, and
      its result is dropped.

      A caller waits when the queue is full, so that a caller cannot fill the
      memory with waiting work.

      After {!stop}, the promise is rejected with {!Stopped}. *)

  val try_detach : t -> ('a -> 'b) -> 'a -> [`Ok of 'b Lwt.t | `Full | `Stopped]
  (** Like {!detach}, but does not wait when the queue is full. Returns [`Full]
      at once, to shed load, and [`Stopped] if the workers are stopped (see
      {!is_stopped}). Otherwise, the job is queued, and [`Ok p] holds its
      result. *)

  val queue_length : t -> int
  (** How many jobs are waiting in the queue. A snapshot. *)

  val is_stopped : t -> bool
  (** Whether the queue is closed: by {!stop}, because all the worker domains
      died, or because [run] refused a task (see {!create}). A snapshot. *)

  val stop : t -> unit Lwt.t
  (** Closes the queue, waits for the jobs in it to run, and joins the worker
      domains. Jobs already in the queue run; callers waiting for room and
      later calls are rejected with {!Stopped}. With [run] given to {!create},
      there is no domain to join: [stop] waits until all the jobs given to
      the pool have finished and all the calls of [run] have returned, and
      does not stop the pool. It then rejects with the first exception that
      a job raised again or that [run] raised, if any.

      If a worker died of an exception that {!Lwt.Exception_filter} does not
      handle, the promise is rejected with that exception once the domains
      have been joined. Each domain is joined from a system thread once its
      work has ended, so the calling loop keeps running meanwhile.

      Canceling the promise does not stop the shutdown, and the workers still
      stop. A later [stop] waits for it and joins their domains. Stopping
      again does nothing more. *)

  val with_workers :
     ?capacity:int
    -> ?domains:int
    -> ?run:((unit -> unit) -> unit)
    -> (t -> 'a Lwt.t)
    -> 'a Lwt.t
  (** [with_workers ?capacity ?domains ?run f] creates workers, passes them to
      [f], and stops and joins them once [f] finishes, whether [f] succeeds,
      fails or is canceled.

      @raise Invalid_argument as {!create} does.
      @raise Failure if a domain cannot be spawned. *)
end
