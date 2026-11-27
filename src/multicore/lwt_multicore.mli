(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(** Communication between Lwt loops running on different domains.

    A pending Lwt promise belongs to the loop that created it. Using it from
    another domain raises {!Lwt.Domain_crossing}. This keeps loops on
    different domains safe, but they need another way to talk to each other.
    This module gives one. *)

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
    Work posted to that loop later is accepted and never runs. Use Lwt on the
    domain before it exits, for instance with {!Loop.self}.

    A loop can still run after it is retired, in a [Domain.at_exit] callback,
    but other domains cannot reach it. So a wait started there fails with this
    exception, instead of waiting forever (awaiting an already-resolved
    {!Ivar.t} still succeeds). *)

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
