(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(** Interaction with the garbage collector *)

(** This module offers a convenient way to add a finalizer launching a
    thread to a value, without having to use [Lwt_unix.run] in the
    finalizer.

    The registered function runs on the loop of the domain that called
    [finalise]. Moreover, it is triggered on that domain via a
    {!Lwt_unix.notification} which can include a small delay.

    Note that the registered function returns [unit Lwt.t]. This implies the
    registered function can only run if the Lwt loop is still running. If the
    Lwt loop is not running when the registered function is invoked, it is
    skipped instead. *)

val finalise : ('a -> unit Lwt.t) -> 'a -> unit
(** [finalise f x] ensures [f x] is evaluated after [x] has been
    garbage collected. If [f x] yields, then Lwt will wait for its
    termination at the end of the program.

    Note that [f x] is not called at garbage collection time, but
    later in the main loop. *)

val finalise_or_exit : ('a -> unit Lwt.t) -> 'a -> unit
(** [finalise_or_exit f x] call [f x] when [x] is garbage collected
    or (exclusively) when the program exits. *)
