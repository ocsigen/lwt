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
    but other domains cannot reach it. So a call started there fails with this
    exception, instead of waiting forever. *)

module Loop : sig
  type t
  (** A handle on a running Lwt loop. Other domains use it to send work to that
      loop. It is plain data, so you can pass it to another domain. *)

  val self : unit -> t
  (** [self ()] is a handle on the loop of the calling domain. The first call
      creates the inbox of the loop and the notification that empties it. A
      domain that never calls it pays nothing.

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
      it must be plain data.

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
