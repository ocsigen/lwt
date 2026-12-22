(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* [Lwt_sequence] is deprecated – we don't want users outside Lwt using it.
   However, it is still used internally by Lwt. So, briefly disable warning 3
   ("deprecated"), and create a local, non-deprecated alias for
   [Lwt_sequence] that can be referred to by the rest of the code in this
   module without triggering any more warnings. *)
module Lwt_sequence = Lwt_sequence
open Lwt.Infix

(* Per domain: iteration hooks run around an iteration of the domain's engine,
   and exit hooks return promises that only the loop of their domain can run.

   On a spawned domain, the slot initializer arranges, with
   [Lwt_dls.at_domain_exit], for the exit hooks to run when the domain exits,
   even if it never calls [run]. The main domain keeps the [Stdlib.at_exit]
   below, so that Lwt's hooks still run after a user's own [at_exit]:
   [Domain.at_exit] callbacks run before them all. *)
type hooks =
  { enter_iter : (unit -> unit) Lwt_sequence.t
  ; leave_iter : (unit -> unit) Lwt_sequence.t
  ; exits : (unit -> unit Lwt.t) Lwt_sequence.t }

let drain_exit_hooks = ref (fun () -> ())

[@@@alert "-trespassing"]

module Lwt_dls = Lwt_dls

[@@@alert "+trespassing"]

let hooks : hooks Lwt_dls.t =
  Lwt_dls.new_key (fun () ->
    if not (Lwt_dls.is_main_domain ())
    then begin
      (* Domain exit callbacks run in reverse order of registration. Creating
         the engine, then the channel, then registering the drain makes the
         drain run while both still exist, and the channel go before the
         engine that watches it. *)
      ignore (Lwt_engine.get () : Lwt_engine.t);
      (Lwt_unix.ensure_channel [@alert "-trespassing"]) ();
      Lwt_dls.at_domain_exit (fun () -> !drain_exit_hooks ())
    end;
    { enter_iter = Lwt_sequence.create ()
    ; leave_iter = Lwt_sequence.create ()
    ; exits = Lwt_sequence.create () })

(* [running] tells if a thread of this domain is running [run], and which one.

   Each domain can run its own loop, so the record is per domain. Any system
   thread of the domain may call [run], but only one at a time: [mutex] lets
   [run] check [state] and update it atomically. *)
type running =
  { mutable state : [`No | `From_somewhere | `From of string]
  ; mutex : Mutex.t
  ; thread_id : int Atomic.t
    (* [thread_id] is the id of the system thread that is running [run], or -1
       when no thread of this domain is running [run].

       Other threads of the domain read [thread_id] without taking [mutex] (see
       [running_on_same_thread_as_loop]), so it is an atomic. *)
  }

let running : running Lwt_dls.t =
  Lwt_dls.new_key (fun () ->
    {state = `No; mutex = Mutex.create (); thread_id = Atomic.make (-1)})

let enter_iter_hooks () = (Lwt_dls.get hooks).enter_iter
let leave_iter_hooks () = (Lwt_dls.get hooks).leave_iter
let exit_hooks () = (Lwt_dls.get hooks).exits
let yield = Lwt.pause
let abandon_yielded_and_paused () = Lwt.abandon_paused ()

let run p =
  let rec run_loop () =
    Lwt_rte.emit_sch_lap ();
    Lwt_unix.write_job_count_runtimte_event ();
    Lwt_rte.emit_paused_count (Lwt.paused_count ());
    match Lwt.poll p with
    | Some x -> x
    | None ->
        (* Call enter hooks. *)
        Lwt_sequence.iter_l (fun f -> f ()) (enter_iter_hooks ());
        (* Do the main loop call. *)
        let should_block_waiting_for_io = Lwt.paused_count () = 0 in
        Lwt_engine.iter should_block_waiting_for_io;
        (* Fulfill paused promises. *)
        Lwt.wakeup_paused ();
        (* Call leave hooks. *)
        Lwt_sequence.iter_l (fun f -> f ()) (leave_iter_hooks ());
        (* Repeat. *)
        run_loop ()
  in
  Lwt_rte.emit_sch_call_begin ();
  Fun.protect
    ~finally:(fun () -> Lwt_rte.emit_sch_call_end ())
    (fun () -> run_loop ())

let finished () =
  let r = Lwt_dls.get running in
  Mutex.lock r.mutex;
  r.state <- `No;
  Atomic.set r.thread_id (-1);
  Mutex.unlock r.mutex

(* [running_on_same_thread_as_loop ()] is [true] when the calling system thread
   is the one running [run] on this domain, or when no thread of this domain is
   running [run]. It is [false] on the other threads of the domain while a
   thread is running [run].

   [Lwt_multicore] uses it to decide whether it can resolve a promise of this
   domain directly. Lwt is not thread-safe, so while a thread runs the loop,
   the other threads of the domain must not resolve its promises: they post the
   resolution to the loop instead.

   Resolving a promise does not need a running loop: [Lwt.wakeup] runs the
   callbacks at once. When no loop runs, nothing prevents two threads of the
   domain from resolving promises at the same time. As always with Lwt, the
   program must ensure that only one thread of a domain uses Lwt at a time.
   [Lwt_multicore] adds a restriction: it only resolves a promise directly on
   the thread that created the promise. *)
let running_on_same_thread_as_loop () =
  let t = Atomic.get (Lwt_dls.get running).thread_id in
  t < 0 || t = Thread.id (Thread.self ())

(* [loop_start_hooks] are the functions that [run] calls when it starts.

   Unlike the hooks above, the list is shared by all the domains:
   [Lwt_multicore] adds a hook when it is initialized, on any domain, and the
   hook must apply to the loops of every domain.

   The hooks run in the order they were added. [add_loop_start_hook] appends
   to the list, so that [run] does not have to reverse it. Adding a hook is
   rare, while every [run] reads the list. *)
let loop_start_hooks : (unit -> unit) list Atomic.t = Atomic.make []

let rec add_loop_start_hook f =
  let hooks = Atomic.get loop_start_hooks in
  if not (Atomic.compare_and_set loop_start_hooks hooks (hooks @ [f]))
  then add_loop_start_hook f

(* [on_loop_start f] makes every later [run], on any domain, call [f] on its own
   domain before it runs its promise. If [f] raises, [run] raises the
   exception. The [run] that runs the exit hooks does not call [f].

   If the calling thread is running [run], [on_loop_start] also calls [f] at
   once, for this loop. This happens when [Dynlink] loads a library while the
   loop runs. Without this call, the loop would only call [f] at its next
   [run]. If another thread of this domain is running [run], [on_loop_start]
   does not call [f]: the calling thread must not use Lwt while the loop runs.

   [Lwt_multicore] uses [on_loop_start] to register every loop, so that a
   promise of any loop can be adopted. *)
let on_loop_start f =
  add_loop_start_hook f;
  let r = Lwt_dls.get running in
  if Atomic.get r.thread_id = Thread.id (Thread.self ()) then f ()

let run_loop_start_hooks () =
  List.iter (fun f -> f ()) (Atomic.get loop_start_hooks)

(* [run_with ~start_hooks p] is [Lwt_main.run p], except that it calls the
   [loop_start_hooks] only when [start_hooks] is [true]. [drain] below passes
   [false] when it runs the exit hooks, since a program or a domain that is
   exiting starts no new work. *)
let run_with ~start_hooks p =
  (* Fail in case a call to Lwt_main.run is nested under another invocation of
     Lwt_main.run on this domain. Another domain running its own loop is not a
     nested call. *)
  let r = Lwt_dls.get running in
  Mutex.lock r.mutex;
  let error_message_if_call_is_nested =
    match r.state with
    (* `From is effectively disabled for the time being, because there is a bug,
       present in all versions of OCaml supported by Lwt, where, with the
       bytecode runtime, if one changes the working directory and then attempts
       to retrieve the backtrace, the runtime calls [abort] at the C level and
       exits the program ungracefully. It is especially likely that a daemon
       would change directory before calling [Lwt_main.run], so we can't have it
       retrieving the backtrace, even though a daemon is not likely to be
       compiled to bytecode.

       This can be addressed with detection. Starting with 4.04, there is a
       type [Sys.backend_type] that could be used. *)
    | `From backtrace_string ->
        Some
          (Printf.sprintf "%s\n%s\n%s"
             "Nested calls to Lwt_main.run are not allowed"
             "Lwt_main.run already called from:" backtrace_string)
    | `From_somewhere -> Some "Nested calls to Lwt_main.run are not allowed"
    | `No ->
        let called_from =
          (* See comment above.
          if Printexc.backtrace_status () then
            let backtrace =
              try raise Exit
              with Exit -> Printexc.get_backtrace ()
            in
            `From backtrace
          else *)
          `From_somewhere
        in
        r.state <- called_from;
        Atomic.set r.thread_id (Thread.id (Thread.self ()));
        None
  in
  Mutex.unlock r.mutex;
  begin match error_message_if_call_is_nested with
  | Some message -> failwith message
  | None -> ()
  end;
  (* If this raises, [finished ()] must still run, or the flag stays set and
     every later [Lwt_main.run] reports a nested call. Hence the call inside
     the [match]. *)
  match
    (Lwt_unix.install_sigchld_handler [@alert "-trespassing"]) ();
    if start_hooks then run_loop_start_hooks ();
    run p
  with
  | result -> finished (); result
  | exception exn when Lwt.Exception_filter.run exn -> finished (); raise exn

let run p = run_with ~start_hooks:true p

let rec call_hooks () =
  match Lwt_sequence.take_opt_l (exit_hooks ()) with
  | None -> Lwt.return_unit
  | Some f ->
      Lwt.catch (fun () -> f ()) (fun _ -> Lwt.return_unit) >>= fun () ->
      call_hooks ()

(* Runs this domain's exit hooks: at process exit on the main domain, through
   the [Stdlib.at_exit] below, and when the domain exits on the others, through
   the [Lwt_dls.at_domain_exit] registered by the [hooks] slot. The
   [finished ()] it calls clears only this domain's flag. *)
let drain () =
  if not (Lwt_sequence.is_empty (exit_hooks ()))
  then begin
    Lwt.abandon_wakeups ();
    (Lwt_unix.wake_pending_notifications [@alert "-trespassing"]) ();
    finished ();
    run_with ~start_hooks:false (call_hooks ())
  end

let () = drain_exit_hooks := drain

(* [drain] can run a callback that raises or calls [exit]. The runtime then runs
   the [at_exit] functions again, except those already started: registering
   again lets the remaining hooks run. *)
let rec drain_at_exit () = at_exit drain_at_exit; drain ()
let () = at_exit drain_at_exit
let at_exit f = ignore (Lwt_sequence.add_l f (exit_hooks ()))

module type Hooks = sig
  type 'return_value kind
  type hook

  val add_first : (unit -> unit kind) -> hook
  val add_last : (unit -> unit kind) -> hook
  val remove : hook -> unit
  val remove_all : unit -> unit
end

module type Hook_sequence = sig
  type 'return_value kind

  (* The sequence is per domain, so it is looked up each time a hook is added or
     removed, rather than once when the functor is applied. *)
  val sequence : unit -> (unit -> unit kind) Lwt_sequence.t
end

module Wrap_hooks (Sequence : Hook_sequence) = struct
  type 'a kind = 'a Sequence.kind
  type hook = (unit -> unit Sequence.kind) Lwt_sequence.node

  let add_first hook_fn =
    let hook_node = Lwt_sequence.add_l hook_fn (Sequence.sequence ()) in
    hook_node

  let add_last hook_fn =
    let hook_node = Lwt_sequence.add_r hook_fn (Sequence.sequence ()) in
    hook_node

  let remove hook_node = Lwt_sequence.remove hook_node

  let remove_all () =
    Lwt_sequence.iter_node_l Lwt_sequence.remove (Sequence.sequence ())
end

module Enter_iter_hooks = Wrap_hooks (struct
    type 'return_value kind = 'return_value

    let sequence = enter_iter_hooks
  end)

module Leave_iter_hooks = Wrap_hooks (struct
    type 'return_value kind = 'return_value

    let sequence = leave_iter_hooks
  end)

module Exit_hooks = Wrap_hooks (struct
    type 'return_value kind = 'return_value Lwt.t

    let sequence = exit_hooks
  end)
