(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* [Lwt_sequence] is deprecated – we don't want users outside Lwt using it.
   However, it is still used internally by Lwt. So, briefly disable warning 3
   ("deprecated"), and create a local, non-deprecated alias for
   [Lwt_sequence] that can be referred to by the rest of the code in this
   module without triggering any more warnings. *)
module Lwt_sequence = Lwt_sequence
open Lwt.Infix

(* +-----------------------------------------------------------------+
   | This domain's notification channel                              |
   +-----------------------------------------------------------------+ *)

(* Jobs, signal handlers and child waiting reach Lwt through a notification
   channel, one per loop. A notification id carries the index of its channel
   in a C table. So a job completion wakes the loop that submitted the job, a
   signal wakes every loop that subscribed to it, and a child's exit wakes the
   loop that waits for it.

   The per-domain state is in [notif_slot] below: the channel, the jobs in
   flight, the signal subscriptions and the children awaited. *)
[@@@alert "-trespassing"]

module Lwt_dls = Lwt_dls

let check_owner = Lwt.Private.check_owner

[@@@alert "+trespassing"]

(* Builds the locks that have no static initializer (Windows). Called once, at
   module initialization, before any other domain exists. *)
external init_notifications : unit -> unit = "lwt_unix_init_notifications"

let () = init_notifications ()

external new_notification_channel :
   unit
  -> Unix.file_descr * int
  = "lwt_unix_new_notification_channel"

external free_notification_channel :
   int
  -> unit
  = "lwt_unix_free_notification_channel"

external reset_notification_channel :
   int
  -> Unix.file_descr
  = "lwt_unix_reset_notification_channel"

external notification_channel_index :
   int
  -> int
  = "lwt_unix_notification_channel_index"

external send_notification : int -> unit = "lwt_unix_send_notification_stub"
external recv_notifications : int -> int array = "lwt_unix_recv_notifications"

external notification_local_count :
   unit
  -> int
  = "lwt_unix_notification_local_count"

external encode_notification :
   int
  -> int
  -> int
  = "lwt_unix_encode_notification"

(* Forward references: draining needs [call_notification], and the exit of a
   domain needs [remove_signal]; both are defined below. Set once, each at the
   end of its section. *)
let drain_notifications : (int -> unit) ref = ref (fun _ -> ())
let drop_signal_subscriptions : (unit -> unit) ref = ref (fun () -> ())

(* Forward reference too, for the same reason: removes a retired channel's
   entries from the table of notifiers, defined with that table below. *)
let purge_notifiers : (int -> unit) ref = ref (fun _ -> ())

(* Declared here rather than where they are used, so that the per-domain record
   below can mention them. *)

type notification = int (* a simple id, carrying its channel's index *)

module Signal_map = Map.Make (struct
    type t = int

    let compare a b = a - b
  end)

type signal_handler =
  { sh_num : int
  ; sh_node : (int -> unit) Lwt_sequence.node
  ; sh_owner : Lwt_dls.token
    (* The loop that registered it: the node above is in that loop's list of
       handlers, which only that loop may touch. *)
  }

and signal_handler_id = signal_handler option ref

type resource_usage = {ru_utime : float; ru_stime : float}

(* Per domain: the channel this loop is woken through, and the engine event
   that watches it, created on first use. The notification ids this domain
   hands out carry the channel's index, so that a pool thread or a signal
   handler can wake the right loop. *)
type notif =
  { chan : int
  ; event : Lwt_engine.event
  ; jobs : (unit Lwt.t * (exn -> unit)) Lwt_sequence.t
    (* The jobs this loop has in flight, with the function that aborts each,
       and their count. Per domain because a completion wakes the loop that
       submitted the job, so that is the loop that must remove the node and
       decrement the count. *)
  ; mutable job_count : int
  ; mutable signals : (notification * (int -> unit) Lwt_sequence.t) Signal_map.t
    (* The signals this loop is subscribed to, with the notification each
       arrives on and the handlers to run. Per domain because a signal is
       delivered to every loop that asked for it, on its own channel: the C side
       keeps one subscriber slot per channel. *)
  ; wait_children :
      ((int * Unix.process_status * resource_usage) Lwt.u
      * Unix.wait_flag list
      * int)
        Lwt_sequence.t
    (* Children this loop is waiting for, and whether it has subscribed to
       SIGCHLD. Per domain for the same reason: each loop reaps the children it
       waits for, woken by its own subscription. *)
  ; mutable sigchld_installed : bool
  ; mutable retired : bool
    (* Set once the channel is retired at domain exit; see [notif_slot]. *)
  ; at_retirement : (unit -> unit) list ref
    (* What to run when this loop is retired, after its exit hooks (see
       [at_loop_exit]). *)
  }

let notif_slot : notif Lwt_dls.t =
  Lwt_dls.new_key (fun () ->
    let fd, chan = new_notification_channel () in
    let event =
      (* Free the channel if the engine fails, or its slot would leak, and
         with it the descriptors. *)
      try Lwt_engine.on_readable fd (fun _ -> !drain_notifications chan)
      with exn ->
        free_notification_channel chan;
        raise exn
    in
    let notif =
      { chan
      ; event
      ; jobs = Lwt_sequence.create ()
      ; job_count = 0
      ; signals = Signal_map.empty
      ; wait_children = Lwt_sequence.create ()
      ; sigchld_installed = false
      ; retired = false
      ; at_retirement = ref [] }
    in
    (* Retire the channel with the domain. An exit hook may need a job
       ([Lwt_io.flush_all] does), so the drain of exit hooks must run while the
       channel lives. On a spawned domain, [Lwt_main] calls {!ensure_channel}
       before registering its drain, which then runs first. On the main domain,
       the drain is a [Stdlib.at_exit], which runs after every
       [Domain.at_exit]. So the channel is never retired there, as the process
       is ending anyway. The C side drops a later completion, since its
       generation is stale.

       A [Domain.at_exit] callback that runs after this one may still use Lwt,
       but nothing that needs a notification: [live_notif] fails. Giving the
       loop a new channel would leak it, since OCaml does not run a callback
       registered during the exit, and there is a fixed number of channels.
       For the same reason, a channel first created in such a callback is
       never retired, and its slot leaks. *)
    if not (Lwt_dls.is_main_domain ())
    then
      Lwt_dls.at_domain_exit (fun () ->
        (* Set first, so that a finalizer that runs during the purge cannot add
           a notification after it. *)
        notif.retired <- true;
        (* Fail the jobs still in flight: their completions would come through
           this channel, and nothing would handle them. A later callback that
           waits for one gets the exception, rather than waiting for ever. *)
        let rec abort () =
          match Lwt_sequence.take_opt_l notif.jobs with
          | Some (_, f) ->
              f (Failure "Lwt_unix: the domain exited while the job ran");
              abort ()
          | None -> ()
        in
        abort ();
        notif.job_count <- 0;
        (* Unsubscribe, or the process-wide handler would stay installed for
           nobody, and swallow the signal. *)
        !drop_signal_subscriptions ();
        (* A callback that raises must not keep the others from running, nor
           the channel from being freed. Its exception goes to
           [Lwt.async_exception_hook]: raised from here, it would skip the
           [Domain.at_exit] callbacks registered before this one. *)
        List.iter
          (fun f -> try f () with exn -> !Lwt.async_exception_hook exn)
          !(notif.at_retirement);
        Lwt_engine.stop_event event;
        (* Forget this loop's notifications before the slot is freed. Once it
           is free, another domain may take it and register notifications with
           the same index, and a later purge would remove those too. Left in
           the table, ours would leak, and after 256 reuses of the slot a stale
           id would reach its new owner. A notification sent between the purge
           and the free lands in a buffer that nobody drains any more. *)
        !purge_notifiers chan;
        free_notification_channel chan);
    notif)

let retired () =
  failwith
    "Lwt_unix: this domain has exited, and its loop can no longer be notified"

let[@inline] self_notif () = Lwt_dls.get notif_slot

(* For what needs a notification, which fails once the channel is retired. *)
let[@inline] live_notif () =
  let notif = Lwt_dls.get notif_slot in
  if notif.retired then retired () else notif

let[@inline] self_channel () = (live_notif ()).chan

(* For [Lwt_main], before it registers the drain of exit hooks; see
   [notif_slot]. *)
let ensure_channel () = ignore (Lwt_dls.get notif_slot)

(* For [Lwt_preemptive], which then runs detached functions directly. *)
let notification_channel_closed () = (self_notif ()).retired

let at_loop_exit f =
  let notif = live_notif () in
  notif.at_retirement := f :: !(notif.at_retirement)

(* +-----------------------------------------------------------------+
   | Configuration                                                   |
   +-----------------------------------------------------------------+ *)

type async_method = Async_none | Async_detach

let default_async_method_var = ref Async_detach

let () =
  try
    match Sys.getenv "LWT_ASYNC_METHOD" with
    | "none" -> default_async_method_var := Async_none
    | "detach" -> default_async_method_var := Async_detach
    | str ->
        Printf.eprintf
          "%s: invalid lwt async method: '%s', must be 'none' or 'detach'\n%!"
          (Filename.basename Sys.executable_name)
          str
  with Not_found -> ()

let default_async_method () = !default_async_method_var
let set_default_async_method am = default_async_method_var := am
let async_method_key = Lwt.new_key ()

let async_method () =
  match Lwt.get async_method_key with
  | Some am -> am
  | None -> !default_async_method_var

let with_async_none f = Lwt.with_value async_method_key (Some Async_none) f
let with_async_detach f = Lwt.with_value async_method_key (Some Async_detach) f

(* +-----------------------------------------------------------------+
   | Notifications management                                        |
   +-----------------------------------------------------------------+ *)

(* Informations about a notifier *)
type notifier =
  { notify_handler : unit -> unit (* The callback *)
  ; notify_once : bool
    (* Whether to remove the notifier after the reception of the first
       notification *)
  }

module Notifiers = Map.Make (Int)

(* Process-wide. Creating and stopping a notification must be safe from any
   thread or domain, like sending one. The table is an immutable map in an
   atomic. An update builds a new map, installs it with a compare-and-set, and
   starts again if the table changed meanwhile.

   A mutex would not do. A GC finalizer or an OCaml signal handler can run in
   the middle of an update, on the same thread, at any allocation or poll
   point. If it creates a notification, it would lock the mutex a second time.
   A finalizer that closes a channel does, since closing is a job. Here, the
   outer update just starts again.

   [last] is the last id handed out. See
   https://github.com/ocsigen/lwt/issues/277 and
   https://github.com/ocsigen/lwt/pull/278 for its initial value. *)
type notifiers = {map : notifier Notifiers.t; last : int}

let notifiers = Atomic.make {map = Notifiers.empty; last = 0x7FFFFFFF - 1000}

(* The id carries the index of the calling domain's channel, so the handler
   runs on the domain that created the notification, whichever domain sends
   it. So [last] is only the local part of the last id, and is process-wide.
   The C side masks it to the bits that index and generation leave, and the
   table detects collisions: an id still registered is skipped.

   A loop has [local_count] local parts. Once they are all taken, creating one
   more fails, rather than search for ever. On a 32-bit platform, that is 32768
   notifications alive on one loop. *)
let local_count = notification_local_count ()

let rec find_free_local map chan local tries =
  if tries = 0
  then
    failwith "Lwt_unix.make_notification: too many notifications on this loop";
  let id = encode_notification chan local in
  (* 0 is never handed out: in the C table of signal subscriptions it means
     nobody. *)
  if id = 0 || Notifiers.mem id map
  then find_free_local map chan (local + 1) (tries - 1)
  else local

let make_notification ?(once = false) f =
  let chan = self_channel () in
  let notifier = {notify_once = once; notify_handler = f} in
  let rec add () =
    let t = Atomic.get notifiers in
    let local = find_free_local t.map chan (t.last + 1) local_count in
    let id = encode_notification chan local in
    let t' = {map = Notifiers.add id notifier t.map; last = local} in
    if Atomic.compare_and_set notifiers t t' then id else add ()
  in
  add ()

let rec stop_notification id =
  let t = Atomic.get notifiers in
  if
    Notifiers.mem id t.map
    && not
         (Atomic.compare_and_set notifiers t
            {t with map = Notifiers.remove id t.map})
  then stop_notification id

let rec purge chan =
  let t = Atomic.get notifiers in
  let map =
    Notifiers.filter (fun id _ -> notification_channel_index id <> chan) t.map
  in
  if map != t.map && not (Atomic.compare_and_set notifiers t {t with map})
  then purge chan

let () = purge_notifiers := purge

let rec set_notification id f =
  let t = Atomic.get notifiers in
  let notifier = Notifiers.find id t.map in
  let map = Notifiers.add id {notifier with notify_handler = f} t.map in
  if not (Atomic.compare_and_set notifiers t {t with map})
  then set_notification id f

let rec call_notification id =
  let t = Atomic.get notifiers in
  match Notifiers.find_opt id t.map with
  | None -> ()
  | Some notifier when not notifier.notify_once -> notifier.notify_handler ()
  | Some notifier ->
      (* The handler runs only if this call is the one that removed it. *)
      if
        Atomic.compare_and_set notifiers t
          {t with map = Notifiers.remove id t.map}
      then notifier.notify_handler ()
      else call_notification id

(* +-----------------------------------------------------------------+
   | Sleepers                                                        |
   +-----------------------------------------------------------------+ *)

let sleep delay =
  let waiter, wakener = Lwt.task () in
  let ev =
    Lwt_engine.on_timer delay false (fun ev ->
      Lwt_engine.stop_event ev; Lwt.wakeup wakener ())
  in
  Lwt.on_cancel waiter (fun () -> Lwt_engine.stop_event ev);
  waiter

let yield = Lwt.pause

let auto_yield timeout =
  let limit = ref (Unix.gettimeofday () +. timeout) in
  fun () ->
    let current = Unix.gettimeofday () in
    if current >= !limit
    then begin
      limit := current +. timeout;
      yield ()
    end
    else Lwt.return_unit

let auto_pause timeout =
  let limit = ref (Unix.gettimeofday () +. timeout) in
  fun () ->
    let current = Unix.gettimeofday () in
    if current >= !limit
    then begin
      limit := current +. timeout;
      Lwt.pause ()
    end
    else Lwt.return_unit

exception Timeout

let timeout d = sleep d >>= fun () -> raise Timeout
let with_timeout d f = Lwt.pick [timeout d; Lwt.apply f ()]

(* +-----------------------------------------------------------------+
   | Jobs                                                            |
   +-----------------------------------------------------------------+ *)

type 'a job

external start_job : 'a job -> async_method -> bool = "lwt_unix_start_job"
(* Starts the given job with given parameters. It returns [true]
   if the job is already terminated. *)

external check_job : 'a job -> int -> bool = "lwt_unix_check_job" "noalloc"
(* Check whether that a job has terminated or not. If it has not
   yet terminated, it is marked so it will send a notification
   when it finishes. *)
[@@ocaml.warning "-3"]

(* Each of these acts on the calling loop's jobs. *)
let rec abort_jobs_aux jobs exn =
  match Lwt_sequence.take_opt_l jobs with
  | Some (_, f) -> f exn; abort_jobs_aux jobs exn
  | None -> ()

let abort_jobs exn = abort_jobs_aux (self_notif ()).jobs exn
let cancel_jobs () = abort_jobs_aux (self_notif ()).jobs Lwt.Canceled

let wait_for_jobs () =
  Lwt.join
    (Lwt_sequence.fold_l (fun (w, _) l -> w :: l) (self_notif ()).jobs [])

let run_job_aux async_method job result =
  (* Checked before the job starts, since its completion needs a
     notification. *)
  let notif = live_notif () in
  (* Starts the job. *)
  if start_job job async_method
  then
    (* The job has already terminated, read and return the result
       immediately. *)
    Lwt.of_result (result job)
  else begin
    (* Thread for the job. *)
    let waiter, wakener = Lwt.wait () in
    (* Add the job to this loop's sequence. *)
    let node =
      Lwt_sequence.add_l
        ( (waiter >>= fun _ -> Lwt.return_unit)
        , fun exn ->
            if Lwt.state waiter = Lwt.Sleep then Lwt.wakeup_exn wakener exn )
        notif.jobs
    in
    notif.job_count <- notif.job_count + 1;
    ignore
      begin
        (* Create the notification for asynchronous wakeup. *)
      let notification =
        make_notification ~once:true (fun () ->
          Lwt_sequence.remove node;
          notif.job_count <- notif.job_count - 1;
          let result = result job in
          if Lwt.state waiter = Lwt.Sleep then Lwt.wakeup_result wakener result)
      in
      (* Give the job some time before we fallback to asynchronous
         notification. *)
      Lwt.pause () >>= fun () ->
      (* The job has terminated, send the result immediately. *)
      if check_job job notification then call_notification notification;
      Lwt.return_unit
      end;
    waiter
  end

let choose_async_method = function
  | Some async_method -> async_method
  | None -> (
    match Lwt.get async_method_key with
    | Some am -> am
    | None -> !default_async_method_var)

external self_result : 'a job -> 'a = "lwt_unix_self_result"
(* returns the result of a job using the [result] field of the C
   job structure. *)

external run_job_sync : 'a job -> 'a = "lwt_unix_run_job_sync"
(* Exeuctes a job synchronously and returns its result. *)

let self_result job =
  try Result.Ok (self_result job)
  with exn when Lwt.Exception_filter.run exn -> Result.Error exn

let run_job ?async_method job =
  let async_method = choose_async_method async_method in
  (* Once the channel is retired, a completion can no longer be notified, so
     the job runs synchronously. *)
  if async_method = Async_none || (self_notif ()).retired
  then
    try Lwt.return (run_job_sync job)
    with exn when Lwt.Exception_filter.run exn -> Lwt.fail exn
  else run_job_aux async_method job self_result

(* +-----------------------------------------------------------------+
   | File descriptor wrappers                                        |
   +-----------------------------------------------------------------+ *)

type state = Opened | Closed | Aborted of exn

type file_descr =
  { fd : Unix.file_descr (* The underlying unix file descriptor *)
  ; mutable state : state (* The state of the file descriptor *)
  ; mutable set_flags : bool (* Whether to set file flags *)
  ; mutable blocking : bool Lwt.t Lazy.t
    (* Is the file descriptor in blocking or non-blocking mode *)
  ; mutable event_readable : Lwt_engine.event option
    (* The event used to check the file descriptor for readability. *)
  ; mutable event_writable : Lwt_engine.event option
    (* The event used to check the file descriptor for writability. *)
  ; hooks_readable : (unit -> unit) Lwt_sequence.t
    (* Hooks to call when the file descriptor becomes readable. *)
  ; hooks_writable : (unit -> unit) Lwt_sequence.t
    (* Hooks to call when the file descriptor becomes writable. *)
  ; owner : Lwt_dls.token
    (* The domain that created the descriptor. Waiting for the descriptor to
       be readable or writable adds an event to the engine of that domain, and
       its hooks run there. Checked in [check_descriptor], which every
       operation calls. *)
  ; shared : bool
    (* Set for [stdin], [stdout] and [stderr], which every loop needs. They are
       blocking, so another domain does not wait for them to be ready: reads
       and writes are jobs of that domain, and the other operations run at
       once, as they would without Lwt. Only the domain that initialized
       Lwt_unix closes or aborts them. *)
  }

external is_socket : Unix.file_descr -> bool = "lwt_unix_is_socket" "noalloc"
[@@ocaml.warning "-3"]

external guess_blocking_job :
   Unix.file_descr
  -> bool job
  = "lwt_unix_guess_blocking_job"

let guess_blocking fd = run_job (guess_blocking_job fd)

let is_blocking ?blocking ?(set_flags = true) fd =
  if Sys.win32
  then
    begin if is_socket fd
    then
      match blocking, set_flags with
      | Some state, false -> lazy (Lwt.return state)
      | Some true, true -> lazy (Unix.clear_nonblock fd; Lwt.return_true)
      | Some false, true -> lazy (Unix.set_nonblock fd; Lwt.return_false)
      | None, false -> lazy Lwt.return_false
      | None, true -> lazy (Unix.set_nonblock fd; Lwt.return_false)
    else
      match blocking with
      | Some state -> lazy (Lwt.return state)
      | None -> lazy Lwt.return_true
    end
  else
    begin match blocking, set_flags with
    | Some state, false -> lazy (Lwt.return state)
    | Some true, true -> lazy (Unix.clear_nonblock fd; Lwt.return_true)
    | Some false, true -> lazy (Unix.set_nonblock fd; Lwt.return_false)
    | None, false -> lazy (guess_blocking fd)
    | None, true ->
        lazy
          ( guess_blocking fd >>= function
            | true -> Unix.clear_nonblock fd; Lwt.return_true
            | false -> Unix.set_nonblock fd; Lwt.return_false )
    end

let mk_ch ?blocking ?(set_flags = true) fd =
  { fd
  ; state = Opened
  ; set_flags
  ; blocking = is_blocking ?blocking ~set_flags fd
  ; event_readable = None
  ; event_writable = None
  ; hooks_readable = Lwt_sequence.create ()
  ; hooks_writable = Lwt_sequence.create ()
  ; shared = false
  ; owner = Lwt_dls.self_token () }

(* The operations that force [ch.blocking] before reaching [check_descriptor]
   call this first: on another domain, forcing [ch.blocking] could run
   [guess_blocking] there, and the lazy value would keep the result for the
   domain that owns the descriptor. A shared standard descriptor passes: its
   mode is blocking, and known from the start. *)
let[@inline] check_descriptor_owner ch =
  if (ch.owner :> int) <> (Lwt_dls.self_token () :> int) && not ch.shared
  then raise Lwt.Domain_crossing

let check_descriptor ch =
  check_descriptor_owner ch;
  match ch.state with
  | Opened -> ()
  | Aborted e -> raise e
  | Closed -> raise (Unix.Unix_error (Unix.EBADF, "check_descriptor", ""))

let state ch = ch.state
let blocking ch = check_descriptor ch; Lazy.force ch.blocking

let set_blocking ?(set_flags = true) ch blocking =
  (* Strictly the owner: the mode of a shared standard descriptor applies to
     the whole process, so only the domain that initialized Lwt_unix may change
     it. *)
  check_owner ch.owner;
  check_descriptor ch;
  ch.set_flags <- set_flags;
  let blocking = is_blocking ~blocking ~set_flags ch.fd in
  (* On a shared descriptor, forced before it is stored: another domain may
     read [ch.blocking] at any time, and a lazy value forced by two domains at
     once fails. *)
  if ch.shared then ignore (Lazy.force blocking);
  ch.blocking <- blocking

external unix_stub_readable : Unix.file_descr -> bool = "lwt_unix_readable"
external unix_stub_writable : Unix.file_descr -> bool = "lwt_unix_writable"

let rec unix_readable fd =
  try
    if Sys.win32
    then Unix.select [fd] [] [] 0.0 <> ([], [], [])
    else unix_stub_readable fd
  with Unix.Unix_error (Unix.EINTR, _, _) -> unix_readable fd

let rec unix_writable fd =
  try
    if Sys.win32
    then Unix.select [] [fd] [] 0.0 <> ([], [], [])
    else unix_stub_writable fd
  with Unix.Unix_error (Unix.EINTR, _, _) -> unix_writable fd

let readable ch = check_descriptor ch; unix_readable ch.fd
let writable ch = check_descriptor ch; unix_writable ch.fd
let set_state ch st = ch.state <- st

let clear_events ch =
  Lwt_sequence.iter_node_l
    (fun node -> Lwt_sequence.remove node; Lwt_sequence.get node ())
    ch.hooks_readable;
  Lwt_sequence.iter_node_l
    (fun node -> Lwt_sequence.remove node; Lwt_sequence.get node ())
    ch.hooks_writable;
  begin match ch.event_readable with
  | Some ev ->
      ch.event_readable <- None;
      Lwt_engine.stop_event ev
  | None -> ()
  end;
  begin match ch.event_writable with
  | Some ev ->
      ch.event_writable <- None;
      Lwt_engine.stop_event ev
  | None -> ()
  end

let abort ch e =
  check_owner ch.owner;
  if ch.state <> Closed
  then begin
    set_state ch (Aborted e); clear_events ch
  end

let unix_file_descr ch = ch.fd
let of_unix_file_descr = mk_ch

(* Shared by every domain (see [shared]). Their blocking mode is settled here,
   once, by forcing it, since a lazy value forced by two domains at once
   fails. *)
let standard fd =
  let ch = {(mk_ch ~set_flags:false ~blocking:true fd) with shared = true} in
  ignore (Lazy.force ch.blocking);
  ch

let stdin = standard Unix.stdin
let stdout = standard Unix.stdout
let stderr = standard Unix.stderr

(* +-----------------------------------------------------------------+
   | Actions on file descriptors                                     |
   +-----------------------------------------------------------------+ *)

type io_event = Read | Write

exception Retry
exception Retry_write
exception Retry_read

type 'a outcome = Success of 'a | Exn of exn | Requeued of io_event

(* Wait a bit, then stop events that are no more used. *)
let stop_events ch =
  Lwt.on_success (Lwt.pause ()) (fun () ->
    if Lwt_sequence.is_empty ch.hooks_readable
    then
      begin match ch.event_readable with
      | Some ev ->
          ch.event_readable <- None;
          Lwt_engine.stop_event ev
      | None -> ()
      end;
    if Lwt_sequence.is_empty ch.hooks_writable
    then
      begin match ch.event_writable with
      | Some ev ->
          ch.event_writable <- None;
          Lwt_engine.stop_event ev
      | None -> ()
      end)

let register_readable ch =
  if ch.event_readable = None
  then
    ch.event_readable <-
      Some
        (Lwt_engine.on_readable ch.fd (fun _ ->
           Lwt_sequence.iter_l (fun f -> f ()) ch.hooks_readable))

let register_writable ch =
  if ch.event_writable = None
  then
    ch.event_writable <-
      Some
        (Lwt_engine.on_writable ch.fd (fun _ ->
           Lwt_sequence.iter_l (fun f -> f ()) ch.hooks_writable))

(* Retry a queued syscall, [wakener] is the thread to wakeup if the
   action succeeds: *)
let rec retry_syscall node event ch wakener action =
  let res =
    try
      check_descriptor ch;
      Success (action ())
    with
    | Retry
    | Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EINTR), _, _)
    | Sys_blocked_io ->
        (* EINTR because we are catching SIG_CHLD hence the system
           call might be interrupted to handle the signal; this lets
           us restart the system call eventually. *)
        Requeued event
    | Retry_read -> Requeued Read
    | Retry_write -> Requeued Write
    | e when Lwt.Exception_filter.run e -> Exn e
  in
  match res with
  | Success v -> Lwt_sequence.remove !node; stop_events ch; Lwt.wakeup wakener v
  | Exn e -> Lwt_sequence.remove !node; stop_events ch; Lwt.wakeup_exn wakener e
  | Requeued event' ->
      if event <> event'
      then begin
        Lwt_sequence.remove !node;
        stop_events ch;
        match event' with
        | Read ->
            node :=
              Lwt_sequence.add_r
                (fun () -> retry_syscall node Read ch wakener action)
                ch.hooks_readable;
            register_readable ch
        | Write ->
            node :=
              Lwt_sequence.add_r
                (fun () -> retry_syscall node Write ch wakener action)
                ch.hooks_writable;
            register_writable ch
      end

let dummy = Lwt_sequence.add_r ignore (Lwt_sequence.create ())

let register_action event ch action =
  (* Another domain gets here only with a shared standard descriptor, since
     any other descriptor fails [check_descriptor]. This happens when the
     domain that initialized Lwt_unix made the descriptor non-blocking, or when
     a call has to be retried, such as an [accept] with no connection yet.
     Waiting would change the shared record and register an event that the
     owner's loop runs. Only the owner can wait for it. *)
  if ch.owner <> Lwt_dls.self_token () then raise Lwt.Domain_crossing;
  let waiter, wakener = Lwt.task () in
  match event with
  | Read ->
      let node = ref dummy in
      node :=
        Lwt_sequence.add_r
          (fun () -> retry_syscall node Read ch wakener action)
          ch.hooks_readable;
      Lwt.on_cancel waiter (fun () -> Lwt_sequence.remove !node; stop_events ch);
      register_readable ch;
      waiter
  | Write ->
      let node = ref dummy in
      node :=
        Lwt_sequence.add_r
          (fun () -> retry_syscall node Write ch wakener action)
          ch.hooks_writable;
      Lwt.on_cancel waiter (fun () -> Lwt_sequence.remove !node; stop_events ch);
      register_writable ch;
      waiter

(* Wraps a system call *)
let rec wrap_syscall event ch action =
  check_descriptor ch;
  Lazy.force ch.blocking >>= fun blocking ->
  try
    (* On a domain other than its owner, a shared standard descriptor is not
       waited for: that would register an event in the owner's engine. *)
    if
      (not blocking)
      || (event = Read && unix_readable ch.fd)
      || (event = Write && unix_writable ch.fd)
      || ch.owner <> Lwt_dls.self_token ()
    then Lwt.return (action ())
    else register_action event ch action
  with
  | Unix.Unix_error (Unix.EINTR, _, _) when ch.owner <> Lwt_dls.self_token () ->
      (* Interrupted by a signal, on a domain other than the owner, which
         cannot wait for the descriptor (see [register_action]): nothing
         happened, so try again. *)
      wrap_syscall event ch action
  | Retry
  | Unix.Unix_error ((Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EINTR), _, _)
  | Sys_blocked_io ->
      (* The action could not be completed immediately, register it: *)
      register_action event ch action
  | Retry_read -> register_action Read ch action
  | Retry_write -> register_action Write ch action
  | e when Lwt.Exception_filter.run e -> Lwt.reraise e

(* +-----------------------------------------------------------------+
   | Basic file input/output                                         |
   +-----------------------------------------------------------------+ *)

type open_flag = Unix.open_flag =
  | O_RDONLY
  | O_WRONLY
  | O_RDWR
  | O_NONBLOCK
  | O_APPEND
  | O_CREAT
  | O_TRUNC
  | O_EXCL
  | O_NOCTTY
  | O_DSYNC
  | O_SYNC
  | O_RSYNC
  | O_SHARE_DELETE
  | O_CLOEXEC
  | O_KEEPEXEC
  | O_NOFOLLOW [@if ocaml_version >= (5, 7, 0)]

external open_job :
   string
  -> Unix.open_flag list
  -> int
  -> (Unix.file_descr * bool) job
  = "lwt_unix_open_job"

let openfile name flags perms =
  if Sys.win32
  then Lwt.return (of_unix_file_descr (Unix.openfile name flags perms))
  else
    run_job (open_job name flags perms) >>= fun (fd, blocking) ->
    Lwt.return (of_unix_file_descr ~blocking fd)

external close_job : Unix.file_descr -> unit job = "lwt_unix_close_job"

let close ch =
  check_owner ch.owner;
  if ch.state = Closed then check_descriptor ch;
  set_state ch Closed;
  clear_events ch;
  if Sys.win32 then Lwt.return (Unix.close ch.fd) else run_job (close_job ch.fd)

type bigarray =
  (char, Bigarray.int8_unsigned_elt, Bigarray.c_layout) Bigarray.Array1.t

let wait_read ch =
  Lwt.catch
    (fun () ->
       (* A shared standard descriptor on a domain other than its owner: no
          event in the owner's engine. The job that follows waits in its worker
          thread. *)
       if readable ch || ch.owner <> Lwt_dls.self_token ()
       then Lwt.return_unit
       else register_action Read ch ignore)
    Lwt.reraise

external stub_read :
   Unix.file_descr
  -> Bytes.t
  -> int
  -> int
  -> int
  = "lwt_unix_read"

external read_job :
   Unix.file_descr
  -> Bytes.t
  -> int
  -> int
  -> int job
  = "lwt_unix_read_job"

external stub_pread :
   Unix.file_descr
  -> Bytes.t
  -> file_offset:int
  -> int
  -> int
  -> int
  = "lwt_unix_pread"

external pread_job :
   Unix.file_descr
  -> Bytes.t
  -> file_offset:int
  -> int
  -> int
  -> int job
  = "lwt_unix_pread_job"

let read ch buf pos len =
  if pos < 0 || len < 0 || pos > Bytes.length buf - len
  then invalid_arg "Lwt_unix.read"
  else begin
    check_descriptor_owner ch;
    Lazy.force ch.blocking >>= function
    | true -> wait_read ch >>= fun () -> run_job (read_job ch.fd buf pos len)
    | false -> wrap_syscall Read ch (fun () -> stub_read ch.fd buf pos len)
  end

let pread ch buf ~file_offset pos len =
  if pos < 0 || len < 0 || pos > Bytes.length buf - len
  then invalid_arg "Lwt_unix.pread"
  else begin
    check_descriptor_owner ch;
    Lazy.force ch.blocking >>= function
    | true ->
        wait_read ch >>= fun () ->
        run_job (pread_job ch.fd buf ~file_offset pos len)
    | false ->
        wrap_syscall Read ch (fun () ->
          stub_pread ch.fd buf ~file_offset pos len)
  end

external stub_read_bigarray :
   Unix.file_descr
  -> bigarray
  -> int
  -> int
  -> int
  = "lwt_unix_bytes_read"

external read_bigarray_job :
   Unix.file_descr
  -> bigarray
  -> int
  -> int
  -> int job
  = "lwt_unix_bytes_read_job"

let read_bigarray function_name fd buf pos len =
  if pos < 0 || len < 0 || pos > Bigarray.Array1.dim buf - len
  then invalid_arg function_name
  else
    blocking fd >>= function
    | true ->
        wait_read fd >>= fun () ->
        run_job (read_bigarray_job (unix_file_descr fd) buf pos len)
    | false ->
        wrap_syscall Read fd (fun () ->
          stub_read_bigarray (unix_file_descr fd) buf pos len)

let wait_write ch =
  Lwt.catch
    (fun () ->
       (* As in [wait_read]. *)
       if writable ch || ch.owner <> Lwt_dls.self_token ()
       then Lwt.return_unit
       else register_action Write ch ignore)
    Lwt.reraise

external stub_write :
   Unix.file_descr
  -> Bytes.t
  -> int
  -> int
  -> int
  = "lwt_unix_write"

external write_job :
   Unix.file_descr
  -> Bytes.t
  -> int
  -> int
  -> int job
  = "lwt_unix_write_job"

external stub_pwrite :
   Unix.file_descr
  -> Bytes.t
  -> file_offset:int
  -> int
  -> int
  -> int
  = "lwt_unix_pwrite"

external pwrite_job :
   Unix.file_descr
  -> Bytes.t
  -> file_offset:int
  -> int
  -> int
  -> int job
  = "lwt_unix_pwrite_job"

let write ch buf pos len =
  if pos < 0 || len < 0 || pos > Bytes.length buf - len
  then invalid_arg "Lwt_unix.write"
  else begin
    check_descriptor_owner ch;
    Lazy.force ch.blocking >>= function
    | true -> wait_write ch >>= fun () -> run_job (write_job ch.fd buf pos len)
    | false -> wrap_syscall Write ch (fun () -> stub_write ch.fd buf pos len)
  end

let pwrite ch buf ~file_offset pos len =
  if pos < 0 || len < 0 || pos > Bytes.length buf - len
  then invalid_arg "Lwt_unix.pwrite"
  else begin
    check_descriptor_owner ch;
    Lazy.force ch.blocking >>= function
    | true ->
        wait_write ch >>= fun () ->
        run_job (pwrite_job ch.fd buf ~file_offset pos len)
    | false ->
        wrap_syscall Write ch (fun () ->
          stub_pwrite ch.fd buf ~file_offset pos len)
  end

let write_string ch buf pos len =
  let buf = Bytes.unsafe_of_string buf in
  write ch buf pos len

let pwrite_string ch buf ~file_offset pos len =
  let buf = Bytes.unsafe_of_string buf in
  pwrite ch buf ~file_offset pos len

external stub_write_bigarray :
   Unix.file_descr
  -> bigarray
  -> int
  -> int
  -> int
  = "lwt_unix_bytes_write"

external write_bigarray_job :
   Unix.file_descr
  -> bigarray
  -> int
  -> int
  -> int job
  = "lwt_unix_bytes_write_job"

let write_bigarray function_name fd buf pos len =
  if pos < 0 || len < 0 || pos > Bigarray.Array1.dim buf - len
  then invalid_arg function_name
  else
    blocking fd >>= function
    | true ->
        wait_write fd >>= fun () ->
        run_job (write_bigarray_job (unix_file_descr fd) buf pos len)
    | false ->
        wrap_syscall Write fd (fun () ->
          stub_write_bigarray (unix_file_descr fd) buf pos len)

module IO_vectors = struct
  type _bigarray = bigarray
  type buffer = Bytes of bytes | Bigarray of _bigarray
  type io_vector = {buffer : buffer; mutable offset : int; mutable length : int}

  (* This representation does not give constant amortized time append across all
     possible operation sequences, but it does for expected typical usage, in
     which some number of append operations is followed by some number of
     flatten operations. *)
  type t =
    { mutable prefix : io_vector list
    ; mutable reversed_suffix : io_vector list
    ; mutable count : int }

  let create () = {prefix = []; reversed_suffix = []; count = 0}

  let byte_count {prefix; reversed_suffix; _} =
    let count_buff = List.fold_left (fun acc {length; _} -> acc + length) 0 in
    count_buff prefix + count_buff reversed_suffix

  let append io_vectors io_vector =
    io_vectors.reversed_suffix <- io_vector :: io_vectors.reversed_suffix;
    io_vectors.count <- io_vectors.count + 1

  let append_bytes io_vectors buffer offset length =
    append io_vectors {buffer = Bytes buffer; offset; length}

  let append_bigarray io_vectors buffer offset length =
    append io_vectors {buffer = Bigarray buffer; offset; length}

  let flatten io_vectors =
    match io_vectors.reversed_suffix with
    | [] -> ()
    | _ ->
        io_vectors.prefix <-
          io_vectors.prefix @ List.rev io_vectors.reversed_suffix;
        io_vectors.reversed_suffix <- []

  let drop io_vectors count =
    flatten io_vectors;
    let rec loop count prefix =
      if count <= 0
      then prefix
      else
        match prefix with
        | [] -> []
        | {length; _} :: rest when length <= count ->
            io_vectors.count <- io_vectors.count - 1;
            loop (count - length) rest
        | first :: _ ->
            first.offset <- first.offset + count;
            first.length <- first.length - count;
            prefix
    in
    io_vectors.prefix <- loop count io_vectors.prefix

  let is_empty io_vectors =
    flatten io_vectors;
    let rec loop = function
      | [] -> true
      | {length = 0; _} :: rest -> loop rest
      | _ -> false
    in
    loop io_vectors.prefix

  external stub_iov_max : unit -> int option = "lwt_unix_iov_max"

  let system_limit = if Sys.win32 then None else stub_iov_max ()

  let check tag io_vector =
    let buffer_length =
      match io_vector.buffer with
      | Bytes s -> Bytes.length s
      | Bigarray a -> Bigarray.Array1.dim a
    in
    if
      io_vector.length < 0 || io_vector.offset < 0
      || io_vector.offset + io_vector.length > buffer_length
    then invalid_arg tag
end

(* Flattens the I/O vectors into a single list, checks their bounds, and
   evaluates to the minimum of: the number of vectors and the system's
   IOV_MAX. *)
let check_io_vectors function_name io_vectors =
  IO_vectors.flatten io_vectors;
  List.iter (IO_vectors.check function_name) io_vectors.IO_vectors.prefix;
  match IO_vectors.system_limit with
  | Some limit when io_vectors.IO_vectors.count > limit -> limit
  | _ -> io_vectors.IO_vectors.count

external stub_readv :
   Unix.file_descr
  -> IO_vectors.io_vector list
  -> int
  -> int
  = "lwt_unix_readv"

external readv_job :
   Unix.file_descr
  -> IO_vectors.t
  -> int
  -> int job
  = "lwt_unix_readv_job"

let readv fd io_vectors =
  let count = check_io_vectors "Lwt_unix.readv" io_vectors in
  if Sys.win32
  then
    match io_vectors.IO_vectors.prefix with
    | [] -> Lwt.return 0
    | first :: _ -> (
      match first.buffer with
      | Bytes buffer -> read fd buffer first.offset first.length
      | Bigarray buffer ->
          read_bigarray "Lwt_unix.readv" fd buffer first.offset first.length)
  else begin
    check_descriptor_owner fd;
    Lazy.force fd.blocking >>= function
    | true ->
        wait_read fd >>= fun () -> run_job (readv_job fd.fd io_vectors count)
    | false ->
        wrap_syscall Read fd (fun () ->
          stub_readv fd.fd io_vectors.IO_vectors.prefix count)
  end

external stub_writev :
   Unix.file_descr
  -> IO_vectors.io_vector list
  -> int
  -> int
  = "lwt_unix_writev"

external writev_job :
   Unix.file_descr
  -> IO_vectors.t
  -> int
  -> int job
  = "lwt_unix_writev_job"

let writev fd io_vectors =
  let count = check_io_vectors "Lwt_unix.writev" io_vectors in
  if Sys.win32
  then
    match io_vectors.IO_vectors.prefix with
    | [] -> Lwt.return 0
    | first :: _ -> (
      match first.buffer with
      | Bytes buffer -> write fd buffer first.offset first.length
      | Bigarray buffer ->
          write_bigarray "Lwt_unix.writev" fd buffer first.offset first.length)
  else begin
    check_descriptor_owner fd;
    Lazy.force fd.blocking >>= function
    | true ->
        wait_write fd >>= fun () -> run_job (writev_job fd.fd io_vectors count)
    | false ->
        wrap_syscall Write fd (fun () ->
          stub_writev fd.fd io_vectors.IO_vectors.prefix count)
  end

(* +-----------------------------------------------------------------+
   | Seeking and truncating                                          |
   +-----------------------------------------------------------------+ *)

type seek_command = Unix.seek_command = SEEK_SET | SEEK_CUR | SEEK_END

external lseek_job :
   Unix.file_descr
  -> int
  -> Unix.seek_command
  -> int job
  = "lwt_unix_lseek_job"

let lseek ch offset whence =
  check_descriptor ch;
  if Sys.win32
  then Lwt.return (Unix.lseek ch.fd offset whence)
  else run_job (lseek_job ch.fd offset whence)

external truncate_job : string -> int -> unit job = "lwt_unix_truncate_job"

let truncate name offset =
  if Sys.win32
  then Lwt.return (Unix.truncate name offset)
  else run_job (truncate_job name offset)

external ftruncate_job :
   Unix.file_descr
  -> int
  -> unit job
  = "lwt_unix_ftruncate_job"

let ftruncate ch offset =
  check_descriptor ch;
  if Sys.win32
  then Lwt.return (Unix.ftruncate ch.fd offset)
  else run_job (ftruncate_job ch.fd offset)

(* +-----------------------------------------------------------------+
   | File system synchronisation                                     |
   +-----------------------------------------------------------------+ *)

external fdatasync_job : Unix.file_descr -> unit job = "lwt_unix_fdatasync_job"

let fdatasync ch =
  check_descriptor ch;
  run_job (fdatasync_job ch.fd)

external fsync_job : Unix.file_descr -> unit job = "lwt_unix_fsync_job"

let fsync ch =
  check_descriptor ch;
  run_job (fsync_job ch.fd)

(* +-----------------------------------------------------------------+
   | File status                                                     |
   +-----------------------------------------------------------------+ *)

type file_perm = Unix.file_perm

type file_kind = Unix.file_kind =
  | S_REG
  | S_DIR
  | S_CHR
  | S_BLK
  | S_LNK
  | S_FIFO
  | S_SOCK

type stats = Unix.stats =
  { st_dev : int
  ; st_ino : int
  ; st_kind : file_kind
  ; st_perm : file_perm
  ; st_nlink : int
  ; st_uid : int
  ; st_gid : int
  ; st_rdev : int
  ; st_size : int
  ; st_atime : float
  ; st_mtime : float
  ; st_ctime : float }

external stat_job : string -> Unix.stats job = "lwt_unix_stat_job"

let stat name =
  if Sys.win32 then Lwt.return (Unix.stat name) else run_job (stat_job name)

external lstat_job : string -> Unix.stats job = "lwt_unix_lstat_job"

let lstat name =
  if Sys.win32 then Lwt.return (Unix.lstat name) else run_job (lstat_job name)

external fstat_job : Unix.file_descr -> Unix.stats job = "lwt_unix_fstat_job"

let fstat ch =
  check_descriptor ch;
  if Sys.win32 then Lwt.return (Unix.fstat ch.fd) else run_job (fstat_job ch.fd)

let file_exists name =
  Lwt.try_bind
    (fun () -> stat name)
    (fun _ -> Lwt.return_true)
    (fun e ->
       match e with Unix.Unix_error _ -> Lwt.return_false | _ -> Lwt.reraise e)

external utimes_job :
   string
  -> float
  -> float
  -> unit job
  = "lwt_unix_utimes_job"

let utimes path atime mtime =
  if Sys.win32
  then Lwt.return (Unix.utimes path atime mtime)
  else run_job (utimes_job path atime mtime)

external isatty_job : Unix.file_descr -> bool job = "lwt_unix_isatty_job"

let isatty ch =
  check_descriptor ch;
  if Sys.win32
  then Lwt.return (Unix.isatty ch.fd)
  else run_job (isatty_job ch.fd)

(* +-----------------------------------------------------------------+
   | File operations on large files                                  |
   +-----------------------------------------------------------------+ *)

module LargeFile = struct
  type stats = Unix.LargeFile.stats =
    { st_dev : int
    ; st_ino : int
    ; st_kind : file_kind
    ; st_perm : file_perm
    ; st_nlink : int
    ; st_uid : int
    ; st_gid : int
    ; st_rdev : int
    ; st_size : int64
    ; st_atime : float
    ; st_mtime : float
    ; st_ctime : float }

  external lseek_64_job :
     Unix.file_descr
    -> int64
    -> Unix.seek_command
    -> int64 job
    = "lwt_unix_lseek_64_job"

  let lseek ch offset whence =
    check_descriptor ch;
    if Sys.win32
    then Lwt.return (Unix.LargeFile.lseek ch.fd offset whence)
    else run_job (lseek_64_job ch.fd offset whence)

  external truncate_64_job :
     string
    -> int64
    -> unit job
    = "lwt_unix_truncate_64_job"

  let truncate name offset =
    if Sys.win32
    then Lwt.return (Unix.LargeFile.truncate name offset)
    else run_job (truncate_64_job name offset)

  external ftruncate_64_job :
     Unix.file_descr
    -> int64
    -> unit job
    = "lwt_unix_ftruncate_64_job"

  let ftruncate ch offset =
    check_descriptor ch;
    if Sys.win32
    then Lwt.return (Unix.LargeFile.ftruncate ch.fd offset)
    else run_job (ftruncate_64_job ch.fd offset)

  external stat_job :
     string
    -> Unix.LargeFile.stats job
    = "lwt_unix_stat_64_job"

  let stat name =
    if Sys.win32
    then Lwt.return (Unix.LargeFile.stat name)
    else run_job (stat_job name)

  external lstat_job :
     string
    -> Unix.LargeFile.stats job
    = "lwt_unix_lstat_64_job"

  let lstat name =
    if Sys.win32
    then Lwt.return (Unix.LargeFile.lstat name)
    else run_job (lstat_job name)

  external fstat_job :
     Unix.file_descr
    -> Unix.LargeFile.stats job
    = "lwt_unix_fstat_64_job"

  let fstat ch =
    check_descriptor ch;
    if Sys.win32
    then Lwt.return (Unix.LargeFile.fstat ch.fd)
    else run_job (fstat_job ch.fd)

  let file_exists name =
    Lwt.try_bind
      (fun () -> stat name)
      (fun _ -> Lwt.return_true)
      (fun e ->
         match e with
         | Unix.Unix_error _ -> Lwt.return_false
         | _ -> Lwt.reraise e)
end

(* +-----------------------------------------------------------------+
   | Operations on file names                                        |
   +-----------------------------------------------------------------+ *)

external unlink_job : string -> unit job = "lwt_unix_unlink_job"

let unlink name =
  if Sys.win32 then Lwt.return (Unix.unlink name) else run_job (unlink_job name)

external rename_job : string -> string -> unit job = "lwt_unix_rename_job"

let rename name1 name2 =
  if Sys.win32
  then Lwt.return (Unix.rename name1 name2)
  else run_job (rename_job name1 name2)

external link_job : string -> string -> unit job = "lwt_unix_link_job"

let link oldpath newpath =
  if Sys.win32
  then Lwt.return (Unix.link oldpath newpath)
  else run_job (link_job oldpath newpath)

(* +-----------------------------------------------------------------+
   | File permissions and ownership                                  |
   +-----------------------------------------------------------------+ *)

external chmod_job : string -> int -> unit job = "lwt_unix_chmod_job"

let chmod name mode =
  if Sys.win32
  then Lwt.return (Unix.chmod name mode)
  else run_job (chmod_job name mode)

external fchmod_job : Unix.file_descr -> int -> unit job = "lwt_unix_fchmod_job"

let fchmod ch mode =
  check_descriptor ch;
  if Sys.win32
  then Lwt.return (Unix.fchmod ch.fd mode)
  else run_job (fchmod_job ch.fd mode)

external chown_job : string -> int -> int -> unit job = "lwt_unix_chown_job"

let chown name uid gid =
  if Sys.win32
  then Lwt.return (Unix.chown name uid gid)
  else run_job (chown_job name uid gid)

external fchown_job :
   Unix.file_descr
  -> int
  -> int
  -> unit job
  = "lwt_unix_fchown_job"

let fchown ch uid gid =
  check_descriptor ch;
  if Sys.win32
  then Lwt.return (Unix.fchown ch.fd uid gid)
  else run_job (fchown_job ch.fd uid gid)

type access_permission = Unix.access_permission = R_OK | W_OK | X_OK | F_OK

external access_job :
   string
  -> Unix.access_permission list
  -> unit job
  = "lwt_unix_access_job"

let access name mode =
  if Sys.win32
  then Lwt.return (Unix.access name mode)
  else run_job (access_job name mode)

(* +-----------------------------------------------------------------+
   | Operations on file descriptors                                  |
   +-----------------------------------------------------------------+ *)

let dup ?cloexec ch =
  check_descriptor ch;
  let fd = Unix.dup ?cloexec ch.fd in
  { fd
  ; state = Opened
  ; set_flags = ch.set_flags
  ; blocking =
      (if ch.set_flags
       then
         lazy
           ( Lazy.force ch.blocking >>= function
             | blocking -> Lazy.force (is_blocking ~blocking fd) )
       else ch.blocking)
  ; event_readable = None
  ; event_writable = None
  ; hooks_readable = Lwt_sequence.create ()
  ; hooks_writable = Lwt_sequence.create ()
  ; (* We own [ch], or it is a shared standard descriptor: the duplicate is
       ours. *)
    owner = Lwt_dls.self_token ()
  ; shared = false }

let dup2 ?cloexec ch1 ch2 =
  check_descriptor ch1;
  (* Strictly the owner of [ch2], as for [set_blocking]: redirecting a shared
     standard descriptor changes it for every domain. *)
  check_owner ch2.owner;
  Unix.dup2 ?cloexec ch1.fd ch2.fd;
  ch2.set_flags <- ch1.set_flags;
  let blocking =
    if ch2.set_flags
    then
      lazy
        ( Lazy.force ch1.blocking >>= function
          | blocking -> Lazy.force (is_blocking ~blocking ch2.fd) )
    else ch1.blocking
  in
  (* The mode of a shared standard descriptor is settled at once, on this
     domain, before it is stored: another domain may read [ch2.blocking] at any
     time, and a lazy value forced by two domains at once fails. [is_blocking]
     guesses the mode with a job, which would still be pending, so the guess
     runs here, synchronously. *)
  let blocking =
    if not ch2.shared
    then blocking
    else if Sys.win32
    then (
      ignore (Lazy.force blocking);
      blocking)
    else
      Lazy.from_val
        (run_job ~async_method:Async_none (guess_blocking_job ch2.fd))
  in
  ch2.blocking <- blocking

let set_close_on_exec ch =
  check_descriptor ch;
  Unix.set_close_on_exec ch.fd

let clear_close_on_exec ch =
  check_descriptor ch;
  Unix.clear_close_on_exec ch.fd

(* +-----------------------------------------------------------------+
   | Directories                                                     |
   +-----------------------------------------------------------------+ *)

external mkdir_job : string -> int -> unit job = "lwt_unix_mkdir_job"

let mkdir name perms =
  if Sys.win32
  then Lwt.return (Unix.mkdir name perms)
  else run_job (mkdir_job name perms)

external rmdir_job : string -> unit job = "lwt_unix_rmdir_job"

let rmdir name =
  if Sys.win32 then Lwt.return (Unix.rmdir name) else run_job (rmdir_job name)

external chdir_job : string -> unit job = "lwt_unix_chdir_job"

let chdir name =
  if Sys.win32 then Lwt.return (Unix.chdir name) else run_job (chdir_job name)

external getcwd_job : unit -> string job = "lwt_unix_getcwd_job"

let getcwd () =
  if Sys.win32 then Lwt.return (Unix.getcwd ()) else run_job (getcwd_job ())

external chroot_job : string -> unit job = "lwt_unix_chroot_job"

let chroot name =
  if Sys.win32 then Lwt.return (Unix.chroot name) else run_job (chroot_job name)

type dir_handle = Unix.dir_handle

external opendir_job : string -> Unix.dir_handle job = "lwt_unix_opendir_job"

let opendir name =
  if Sys.win32
  then Lwt.return (Unix.opendir name)
  else run_job (opendir_job name)

external valid_dir : Unix.dir_handle -> bool = "lwt_unix_valid_dir"
external readdir_job : Unix.dir_handle -> string job = "lwt_unix_readdir_job"

let readdir handle =
  if Sys.win32
  then Lwt.return (Unix.readdir handle)
  else if valid_dir handle
  then run_job (readdir_job handle)
  else Lwt.fail Unix.(Unix_error (EBADF, "Lwt_unix.readdir", ""))

external readdir_n_job :
   Unix.dir_handle
  -> int
  -> string array job
  = "lwt_unix_readdir_n_job"

let readdir_n handle count =
  if count < 0
  then Lwt.fail (Invalid_argument "Lwt_unix.readdir_n")
  else if Sys.win32
  then
    let array = Array.make count "" in
    let rec fill i =
      if i = count
      then Lwt.return array
      else
        match array.(i) <- Unix.readdir handle with
        | exception End_of_file -> Lwt.return (Array.sub array 0 i)
        | () -> fill (i + 1)
    in
    fill 0
  else if valid_dir handle
  then run_job (readdir_n_job handle count)
  else Lwt.fail Unix.(Unix_error (EBADF, "Lwt_unix.readdir_n", ""))

external rewinddir_job : Unix.dir_handle -> unit job = "lwt_unix_rewinddir_job"

let rewinddir handle =
  if Sys.win32
  then Lwt.return (Unix.rewinddir handle)
  else if valid_dir handle
  then run_job (rewinddir_job handle)
  else Lwt.fail Unix.(Unix_error (EBADF, "Lwt_unix.rewinddir", ""))

external closedir_job : Unix.dir_handle -> unit job = "lwt_unix_closedir_job"
external invalidate_dir : Unix.dir_handle -> unit = "lwt_unix_invalidate_dir"

let closedir handle =
  if Sys.win32
  then Lwt.return (Unix.closedir handle)
  else if valid_dir handle
  then (
    run_job (closedir_job handle) >>= fun () ->
    invalidate_dir handle; Lwt.return_unit)
  else Lwt.fail Unix.(Unix_error (EBADF, "Lwt_unix.closedir", ""))

type list_directory_state =
  | LDS_not_started
  | LDS_listing of Unix.dir_handle
  | LDS_done

let cleanup_dir_handle state =
  match !state with
  | LDS_listing handle -> ignore (closedir handle)
  | LDS_not_started | LDS_done -> ()

let files_of_directory path =
  let chunk_size = 1024 in
  let state = ref LDS_not_started in
  Lwt_stream.concat
    (Lwt_stream.from (fun () ->
       match !state with
       | LDS_not_started ->
           opendir path >>= fun handle ->
           Lwt.catch
             (fun () -> readdir_n handle chunk_size)
             (fun exn -> closedir handle >>= fun () -> Lwt.reraise exn)
           >>= fun entries ->
           if Array.length entries < chunk_size
           then begin
             state := LDS_done;
             closedir handle >>= fun () ->
             Lwt.return (Some (Lwt_stream.of_array entries))
           end
           else begin
             state := LDS_listing handle;
             Gc.finalise cleanup_dir_handle state;
             Lwt.return (Some (Lwt_stream.of_array entries))
           end
       | LDS_listing handle ->
           Lwt.catch
             (fun () -> readdir_n handle chunk_size)
             (fun exn -> closedir handle >>= fun () -> Lwt.reraise exn)
           >>= fun entries ->
           if Array.length entries < chunk_size
           then begin
             state := LDS_done;
             closedir handle >>= fun () ->
             Lwt.return (Some (Lwt_stream.of_array entries))
           end
           else Lwt.return (Some (Lwt_stream.of_array entries))
       | LDS_done -> Lwt.return_none))

(* +-----------------------------------------------------------------+
   | Pipes and redirections                                          |
   +-----------------------------------------------------------------+ *)

let pipe ?cloexec () =
  let out_fd, in_fd = Unix.pipe ?cloexec () in
  mk_ch ~blocking:Sys.win32 out_fd, mk_ch ~blocking:Sys.win32 in_fd

let pipe_in ?cloexec () =
  let out_fd, in_fd = Unix.pipe ?cloexec () in
  mk_ch ~blocking:Sys.win32 out_fd, in_fd

let pipe_out ?cloexec () =
  let out_fd, in_fd = Unix.pipe ?cloexec () in
  out_fd, mk_ch ~blocking:Sys.win32 in_fd

external mkfifo_job : string -> int -> unit job = "lwt_unix_mkfifo_job"

let mkfifo name perms =
  if Sys.win32
  then Lwt.return (Unix.mkfifo name perms)
  else run_job (mkfifo_job name perms)

(* +-----------------------------------------------------------------+
   | Symbolic links                                                  |
   +-----------------------------------------------------------------+ *)

external symlink_job : string -> string -> unit job = "lwt_unix_symlink_job"

let symlink ?to_dir name1 name2 =
  if Sys.win32
  then Lwt.return (Unix.symlink ?to_dir name1 name2)
  else run_job (symlink_job name1 name2)

external readlink_job : string -> string job = "lwt_unix_readlink_job"

let readlink name =
  if Sys.win32
  then Lwt.return (Unix.readlink name)
  else run_job (readlink_job name)

(* +-----------------------------------------------------------------+
   | Locking                                                         |
   +-----------------------------------------------------------------+ *)

type lock_command = Unix.lock_command =
  | F_ULOCK
  | F_LOCK
  | F_TLOCK
  | F_TEST
  | F_RLOCK
  | F_TRLOCK

external lockf_job :
   Unix.file_descr
  -> Unix.lock_command
  -> int
  -> unit job
  = "lwt_unix_lockf_job"

let lockf ch cmd size =
  check_descriptor ch;
  if Sys.win32
  then Lwt.return (Unix.lockf ch.fd cmd size)
  else run_job (lockf_job ch.fd cmd size)

(* +-----------------------------------------------------------------+
   | User id, group id                                               |
   +-----------------------------------------------------------------+ *)

type passwd_entry = Unix.passwd_entry =
  { pw_name : string
  ; pw_passwd : string
  ; pw_uid : int
  ; pw_gid : int
  ; pw_gecos : string
  ; pw_dir : string
  ; pw_shell : string }

type group_entry = Unix.group_entry =
  {gr_name : string; gr_passwd : string; gr_gid : int; gr_mem : string array}

external getlogin_job : unit -> string job = "lwt_unix_getlogin_job"

let getlogin () =
  if Sys.win32 || Lwt_config.android
  then Lwt.return (Unix.getlogin ())
  else run_job (getlogin_job ())

external getpwnam_job :
   string
  -> Unix.passwd_entry job
  = "lwt_unix_getpwnam_job"

let getpwnam name =
  if Sys.win32 || Lwt_config.android
  then Lwt.return (Unix.getpwnam name)
  else run_job (getpwnam_job name)

external getgrnam_job : string -> Unix.group_entry job = "lwt_unix_getgrnam_job"

let getgrnam name =
  if Sys.win32 || Lwt_config.android
  then Lwt.return (Unix.getgrnam name)
  else run_job (getgrnam_job name)

external getpwuid_job : int -> Unix.passwd_entry job = "lwt_unix_getpwuid_job"

let getpwuid uid =
  if Sys.win32 || Lwt_config.android
  then Lwt.return (Unix.getpwuid uid)
  else run_job (getpwuid_job uid)

external getgrgid_job : int -> Unix.group_entry job = "lwt_unix_getgrgid_job"

let getgrgid gid =
  if Sys.win32 || Lwt_config.android
  then Lwt.return (Unix.getgrgid gid)
  else run_job (getgrgid_job gid)

(* +-----------------------------------------------------------------+
   | Sockets                                                         |
   +-----------------------------------------------------------------+ *)

type msg_flag = Unix.msg_flag = MSG_OOB | MSG_DONTROUTE | MSG_PEEK

external stub_recv :
   Unix.file_descr
  -> Bytes.t
  -> int
  -> int
  -> Unix.msg_flag list
  -> int
  = "lwt_unix_recv"

let recv ch buf pos len flags =
  if pos < 0 || len < 0 || pos > Bytes.length buf - len
  then invalid_arg "Lwt_unix.recv"
  else
    let do_recv = if Sys.win32 then Unix.recv else stub_recv in
    wrap_syscall Read ch (fun () -> do_recv ch.fd buf pos len flags)

external stub_send :
   Unix.file_descr
  -> Bytes.t
  -> int
  -> int
  -> Unix.msg_flag list
  -> int
  = "lwt_unix_send"

let send ch buf pos len flags =
  if pos < 0 || len < 0 || pos > Bytes.length buf - len
  then invalid_arg "Lwt_unix.send"
  else
    let do_send = if Sys.win32 then Unix.send else stub_send in
    wrap_syscall Write ch (fun () -> do_send ch.fd buf pos len flags)

external stub_recvfrom :
   Unix.file_descr
  -> Bytes.t
  -> int
  -> int
  -> Unix.msg_flag list
  -> int * Unix.sockaddr
  = "lwt_unix_recvfrom"

let recvfrom ch buf pos len flags =
  if pos < 0 || len < 0 || pos > Bytes.length buf - len
  then invalid_arg "Lwt_unix.recvfrom"
  else
    let do_recvfrom = if Sys.win32 then Unix.recvfrom else stub_recvfrom in
    wrap_syscall Read ch (fun () -> do_recvfrom ch.fd buf pos len flags)

external stub_sendto :
   Unix.file_descr
  -> Bytes.t
  -> int
  -> int
  -> Unix.msg_flag list
  -> Unix.sockaddr
  -> int
  = "lwt_unix_sendto_byte" "lwt_unix_sendto"

let sendto ch buf pos len flags addr =
  if pos < 0 || len < 0 || pos > Bytes.length buf - len
  then invalid_arg "Lwt_unix.sendto"
  else
    let do_sendto = if Sys.win32 then Unix.sendto else stub_sendto in
    wrap_syscall Write ch (fun () -> do_sendto ch.fd buf pos len flags addr)

external stub_recv_msg :
   Unix.file_descr
  -> int
  -> IO_vectors.io_vector list
  -> int * Unix.file_descr list
  = "lwt_unix_recv_msg"

let recv_msg ~socket ~io_vectors =
  let count = check_io_vectors "Lwt_unix.recv_msg" io_vectors in
  wrap_syscall Read socket (fun () ->
    stub_recv_msg socket.fd count io_vectors.IO_vectors.prefix)

external stub_send_msg :
   Unix.file_descr
  -> int
  -> IO_vectors.io_vector list
  -> int
  -> Unix.file_descr list
  -> Unix.sockaddr option
  -> int
  = "lwt_unix_send_msg_byte" "lwt_unix_send_msg"

let send_msg ~socket ~io_vectors ~fds =
  let vector_count = check_io_vectors "Lwt_unix.send_msg" io_vectors in
  let fd_count = List.length fds in
  wrap_syscall Write socket (fun () ->
    stub_send_msg socket.fd vector_count io_vectors.IO_vectors.prefix fd_count
      fds None)

let send_msgto ~socket ~io_vectors ~fds ~dest =
  let vector_count = check_io_vectors "Lwt_unix.send_msgto" io_vectors in
  let fd_count = List.length fds in
  wrap_syscall Write socket (fun () ->
    stub_send_msg socket.fd vector_count io_vectors.IO_vectors.prefix fd_count
      fds (Some dest))

type inet_addr = Unix.inet_addr
type socket_domain = Unix.socket_domain = PF_UNIX | PF_INET | PF_INET6

type socket_type = Unix.socket_type =
  | SOCK_STREAM
  | SOCK_DGRAM
  | SOCK_RAW
  | SOCK_SEQPACKET

type sockaddr = Unix.sockaddr =
  | ADDR_UNIX of string
  | ADDR_INET of inet_addr * int

let socket ?cloexec dom typ proto =
  let s = Unix.socket ?cloexec dom typ proto in
  mk_ch ~blocking:false s

type shutdown_command = Unix.shutdown_command =
  | SHUTDOWN_RECEIVE
  | SHUTDOWN_SEND
  | SHUTDOWN_ALL

let shutdown ch shutdown_command =
  check_descriptor ch;
  Unix.shutdown ch.fd shutdown_command

external stub_socketpair :
   ?cloexec:bool
  -> socket_domain
  -> socket_type
  -> int
  -> Unix.file_descr * Unix.file_descr
  = "lwt_unix_socketpair_stub"

let socketpair ?cloexec dom typ proto =
  let s1, s2 =
    if Sys.win32 && dom <> Unix.PF_UNIX
    then stub_socketpair ?cloexec dom typ proto
    else Unix.socketpair ?cloexec dom typ proto
  in
  mk_ch ~blocking:false s1, mk_ch ~blocking:false s2

external accept4 :
   ?cloexec:bool
  -> nonblock:bool
  -> Unix.file_descr
  -> Unix.file_descr * Unix.sockaddr
  = "lwt_unix_accept4"

let accept_and_set_nonblock ?cloexec ch_fd =
  if Lwt_config._HAVE_ACCEPT4
  then
    let fd, addr = accept4 ?cloexec ~nonblock:true ch_fd in
    mk_ch ~blocking:false ~set_flags:false fd, addr
  else
    let fd, addr = Unix.accept ?cloexec ch_fd in
    mk_ch ~blocking:false fd, addr

let accept ?cloexec ch =
  wrap_syscall Read ch (fun _ -> accept_and_set_nonblock ?cloexec ch.fd)

let accept_n ?cloexec ch n =
  let l = ref [] in
  check_descriptor_owner ch;
  Lazy.force ch.blocking >>= fun blocking ->
  Lwt.catch
    (fun () ->
       wrap_syscall Read ch begin fun () ->
           begin try
             for _i = 1 to n do
               if blocking && not (unix_readable ch.fd) then raise Retry;
               l := accept_and_set_nonblock ?cloexec ch.fd :: !l
             done
           with
           | Unix.Unix_error
               ((Unix.EAGAIN | Unix.EWOULDBLOCK | Unix.EINTR), _, _)
           | Retry
           when !l <> []
           ->
             (* Ignore blocking errors if we have at least one file-descriptor: *)
             ()
           end;
           List.rev !l, None
         end)
    (fun exn -> Lwt.return (List.rev !l, Some exn))

let connect ch addr =
  if Sys.win32
  then
    (* [in_progress] tell whether connection has started but not
       terminated: *)
    let in_progress = ref false in
    wrap_syscall Write ch begin fun () ->
        if !in_progress
        then
          (* Nothing works without this test and i have no idea why... *)
          if writable ch
          then
            try Unix.connect ch.fd addr
            with Unix.Unix_error (Unix.EISCONN, _, _) ->
              (* This is the windows way of telling that the connection
                 has completed. *)
              ()
          else raise Retry
        else
          try Unix.connect ch.fd addr
          with Unix.Unix_error (Unix.EWOULDBLOCK, _, _) ->
            in_progress := true;
            raise Retry
      end
  else
    (* [in_progress] tell whether connection has started but not
       terminated: *)
    let in_progress = ref false in
    wrap_syscall Write ch begin fun () ->
        if !in_progress
        then
          (* If the connection is in progress, [getsockopt_error] tells
             whether it succceed: *)
          match Unix.getsockopt_error ch.fd with
          | None ->
              (* The socket is connected *)
              ()
          | Some err ->
              (* An error happened: *)
              raise (Unix.Unix_error (err, "connect", ""))
        else
          try
            (* We should pass only one time here, unless the system call
               is interrupted by a signal: *)
            Unix.connect ch.fd addr
          with Unix.Unix_error (Unix.EINPROGRESS, _, _) ->
            in_progress := true;
            raise Retry
      end

external bind_job :
   Unix.file_descr
  -> Unix.sockaddr
  -> unit job
  = "lwt_unix_bind_job"

let bind fd addr =
  check_descriptor fd;
  match Sys.win32, addr with
  | true, _ | false, Unix.ADDR_INET _ -> Lwt.return (Unix.bind fd.fd addr)
  | false, Unix.ADDR_UNIX _ -> run_job (bind_job fd.fd addr)

let listen ch cnt = check_descriptor ch; Unix.listen ch.fd cnt

external somaxconn : unit -> int = "lwt_unix_somaxconn"

let getpeername ch = check_descriptor ch; Unix.getpeername ch.fd
let getsockname ch = check_descriptor ch; Unix.getsockname ch.fd

type credentials = {cred_pid : int; cred_uid : int; cred_gid : int}

external stub_get_credentials :
   Unix.file_descr
  -> credentials
  = "lwt_unix_get_credentials"

let get_credentials ch = check_descriptor ch; stub_get_credentials ch.fd

(* +-----------------------------------------------------------------+
   | Socket options                                                  |
   +-----------------------------------------------------------------+ *)

type socket_bool_option = Unix.socket_bool_option =
  | SO_DEBUG
  | SO_BROADCAST
  | SO_REUSEADDR
  | SO_KEEPALIVE
  | SO_DONTROUTE
  | SO_OOBINLINE
  | SO_ACCEPTCONN
  | TCP_NODELAY
  | IPV6_ONLY
  | SO_REUSEPORT

type socket_int_option = Unix.socket_int_option =
  | SO_SNDBUF
  | SO_RCVBUF
  | SO_ERROR [@ocaml.deprecated "Use Unix.getsockopt_error instead."]
  | SO_TYPE
  | SO_RCVLOWAT
  | SO_SNDLOWAT

type socket_optint_option = Unix.socket_optint_option = SO_LINGER

type socket_float_option = Unix.socket_float_option =
  | SO_RCVTIMEO
  | SO_SNDTIMEO

let getsockopt ch opt = check_descriptor ch; Unix.getsockopt ch.fd opt

let setsockopt ch opt x =
  check_descriptor ch;
  Unix.setsockopt ch.fd opt x

let getsockopt_int ch opt =
  check_descriptor ch;
  Unix.getsockopt_int ch.fd opt

let setsockopt_int ch opt x =
  check_descriptor ch;
  Unix.setsockopt_int ch.fd opt x

let getsockopt_optint ch opt =
  check_descriptor ch;
  Unix.getsockopt_optint ch.fd opt

let setsockopt_optint ch opt x =
  check_descriptor ch;
  Unix.setsockopt_optint ch.fd opt x

let getsockopt_float ch opt =
  check_descriptor ch;
  Unix.getsockopt_float ch.fd opt

let setsockopt_float ch opt x =
  check_descriptor ch;
  Unix.setsockopt_float ch.fd opt x

let getsockopt_error ch =
  check_descriptor ch;
  Unix.getsockopt_error ch.fd

(* +-----------------------------------------------------------------+
   | Multicast functions                                             |
   +-----------------------------------------------------------------+ *)

external stub_mcast_set_loop :
   Unix.file_descr
  -> bool
  -> unit
  = "lwt_unix_mcast_set_loop"

external stub_mcast_set_ttl :
   Unix.file_descr
  -> int
  -> unit
  = "lwt_unix_mcast_set_ttl"

type mcast_action = Add | Drop

external stub_mcast_modify_membership :
   Unix.file_descr
  -> mcast_action
  -> Unix.inet_addr
  -> Unix.inet_addr
  -> unit
  = "lwt_unix_mcast_modify_membership"

let mcast_set_loop ch flag =
  check_descriptor ch;
  stub_mcast_set_loop ch.fd flag

let mcast_set_ttl ch ttl =
  check_descriptor ch;
  stub_mcast_set_ttl ch.fd ttl

let mcast_add_membership ch ?(ifname = Unix.inet_addr_any) addr =
  check_descriptor ch;
  stub_mcast_modify_membership ch.fd Add ifname addr

let mcast_drop_membership ch ?(ifname = Unix.inet_addr_any) addr =
  check_descriptor ch;
  stub_mcast_modify_membership ch.fd Drop ifname addr

(* +-----------------------------------------------------------------+
   | Host and protocol databases                                     |
   +-----------------------------------------------------------------+ *)

type host_entry = Unix.host_entry =
  { h_name : string
  ; h_aliases : string array
  ; h_addrtype : socket_domain
  ; h_addr_list : inet_addr array }

type protocol_entry = Unix.protocol_entry =
  {p_name : string; p_aliases : string array; p_proto : int}

type service_entry = Unix.service_entry =
  {s_name : string; s_aliases : string array; s_port : int; s_proto : string}

external gethostname_job : unit -> string job = "lwt_unix_gethostname_job"

let gethostname () =
  if Sys.win32
  then Lwt.return (Unix.gethostname ())
  else run_job (gethostname_job ())

let hostent_mutex = Lwt_mutex.create ()

external gethostbyname_job :
   string
  -> Unix.host_entry job
  = "lwt_unix_gethostbyname_job"

let gethostbyname name =
  if Sys.win32
  then Lwt.return (Unix.gethostbyname name)
  else if Lwt_config._HAVE_REENTRANT_HOSTENT
  then run_job (gethostbyname_job name)
  else
    Lwt_mutex.with_lock hostent_mutex (fun () ->
      run_job (gethostbyname_job name))

external gethostbyaddr_job :
   Unix.inet_addr
  -> Unix.host_entry job
  = "lwt_unix_gethostbyaddr_job"

let gethostbyaddr addr =
  if Sys.win32
  then Lwt.return (Unix.gethostbyaddr addr)
  else if Lwt_config._HAVE_REENTRANT_HOSTENT
  then run_job (gethostbyaddr_job addr)
  else
    Lwt_mutex.with_lock hostent_mutex (fun () ->
      run_job (gethostbyaddr_job addr))

let protoent_mutex =
  if Sys.win32 || Lwt_config._HAVE_NETDB_REENTRANT
  then hostent_mutex
  else Lwt_mutex.create ()

external getprotobyname_job :
   string
  -> Unix.protocol_entry job
  = "lwt_unix_getprotobyname_job"

let getprotobyname name =
  if Sys.win32
  then Lwt.return (Unix.getprotobyname name)
  else if Lwt_config._HAVE_NETDB_REENTRANT
  then run_job (getprotobyname_job name)
  else
    Lwt_mutex.with_lock protoent_mutex (fun () ->
      run_job (getprotobyname_job name))

external getprotobynumber_job :
   int
  -> Unix.protocol_entry job
  = "lwt_unix_getprotobynumber_job"

let getprotobynumber number =
  if Sys.win32
  then Lwt.return (Unix.getprotobynumber number)
  else if Lwt_config._HAVE_NETDB_REENTRANT
  then run_job (getprotobynumber_job number)
  else
    Lwt_mutex.with_lock protoent_mutex (fun () ->
      run_job (getprotobynumber_job number))

(* TODO: Not used anywhere, and that might be a bug. *)
let _servent_mutex =
  if Sys.win32 || Lwt_config._HAVE_NETDB_REENTRANT
  then hostent_mutex
  else Lwt_mutex.create ()

external getservbyname_job :
   string
  -> string
  -> Unix.service_entry job
  = "lwt_unix_getservbyname_job"

let getservbyname name x =
  if Sys.win32
  then Lwt.return (Unix.getservbyname name x)
  else if Lwt_config._HAVE_NETDB_REENTRANT
  then run_job (getservbyname_job name x)
  else
    Lwt_mutex.with_lock protoent_mutex (fun () ->
      run_job (getservbyname_job name x))

external getservbyport_job :
   int
  -> string
  -> Unix.service_entry job
  = "lwt_unix_getservbyport_job"

let getservbyport port x =
  if Sys.win32
  then Lwt.return (Unix.getservbyport port x)
  else if Lwt_config._HAVE_NETDB_REENTRANT
  then run_job (getservbyport_job port x)
  else
    Lwt_mutex.with_lock protoent_mutex (fun () ->
      run_job (getservbyport_job port x))

type addr_info = Unix.addr_info =
  { ai_family : socket_domain
  ; ai_socktype : socket_type
  ; ai_protocol : int
  ; ai_addr : sockaddr
  ; ai_canonname : string }

type getaddrinfo_option = Unix.getaddrinfo_option =
  | AI_FAMILY of socket_domain
  | AI_SOCKTYPE of socket_type
  | AI_PROTOCOL of int
  | AI_NUMERICHOST
  | AI_CANONNAME
  | AI_PASSIVE

external getaddrinfo_job :
   string
  -> string
  -> Unix.getaddrinfo_option list
  -> Unix.addr_info list job
  = "lwt_unix_getaddrinfo_job"

let getaddrinfo host service opts =
  if Sys.win32
  then Lwt.return (Unix.getaddrinfo host service opts)
  else
    run_job (getaddrinfo_job host service opts) >>= fun l ->
    Lwt.return (List.rev l)

type name_info = Unix.name_info = {ni_hostname : string; ni_service : string}

type getnameinfo_option = Unix.getnameinfo_option =
  | NI_NOFQDN
  | NI_NUMERICHOST
  | NI_NAMEREQD
  | NI_NUMERICSERV
  | NI_DGRAM

external getnameinfo_job :
   Unix.sockaddr
  -> Unix.getnameinfo_option list
  -> Unix.name_info job
  = "lwt_unix_getnameinfo_job"

let getnameinfo addr opts =
  if Sys.win32
  then Lwt.return (Unix.getnameinfo addr opts)
  else run_job (getnameinfo_job addr opts)

(* +-----------------------------------------------------------------+
   | Terminal interface                                              |
   +-----------------------------------------------------------------+ *)

type terminal_io = Unix.terminal_io =
  { mutable c_ignbrk : bool
  ; mutable c_brkint : bool
  ; mutable c_ignpar : bool
  ; mutable c_parmrk : bool
  ; mutable c_inpck : bool
  ; mutable c_istrip : bool
  ; mutable c_inlcr : bool
  ; mutable c_igncr : bool
  ; mutable c_icrnl : bool
  ; mutable c_ixon : bool
  ; mutable c_ixoff : bool
  ; mutable c_opost : bool
  ; mutable c_obaud : int
  ; mutable c_ibaud : int
  ; mutable c_csize : int
  ; mutable c_cstopb : int
  ; mutable c_cread : bool
  ; mutable c_parenb : bool
  ; mutable c_parodd : bool
  ; mutable c_hupcl : bool
  ; mutable c_clocal : bool
  ; mutable c_isig : bool
  ; mutable c_icanon : bool
  ; mutable c_noflsh : bool
  ; mutable c_echo : bool
  ; mutable c_echoe : bool
  ; mutable c_echok : bool
  ; mutable c_echonl : bool
  ; mutable c_vintr : char
  ; mutable c_vquit : char
  ; mutable c_verase : char
  ; mutable c_vkill : char
  ; mutable c_veof : char
  ; mutable c_veol : char
  ; mutable c_vmin : int
  ; mutable c_vtime : int
  ; mutable c_vstart : char
  ; mutable c_vstop : char }

type setattr_when = Unix.setattr_when = TCSANOW | TCSADRAIN | TCSAFLUSH
type flush_queue = Unix.flush_queue = TCIFLUSH | TCOFLUSH | TCIOFLUSH
type flow_action = Unix.flow_action = TCOOFF | TCOON | TCIOFF | TCION

external tcgetattr_job :
   Unix.file_descr
  -> Unix.terminal_io job
  = "lwt_unix_tcgetattr_job"

let tcgetattr ch =
  check_descriptor ch;
  if Sys.win32
  then Lwt.return (Unix.tcgetattr ch.fd)
  else run_job (tcgetattr_job ch.fd)

external tcsetattr_job :
   Unix.file_descr
  -> Unix.setattr_when
  -> Unix.terminal_io
  -> unit job
  = "lwt_unix_tcsetattr_job"

let tcsetattr ch when_ attrs =
  check_descriptor ch;
  if Sys.win32
  then Lwt.return (Unix.tcsetattr ch.fd when_ attrs)
  else run_job (tcsetattr_job ch.fd when_ attrs)

external tcsendbreak_job :
   Unix.file_descr
  -> int
  -> unit job
  = "lwt_unix_tcsendbreak_job"

let tcsendbreak ch delay =
  check_descriptor ch;
  if Sys.win32
  then Lwt.return (Unix.tcsendbreak ch.fd delay)
  else run_job (tcsendbreak_job ch.fd delay)

external tcdrain_job : Unix.file_descr -> unit job = "lwt_unix_tcdrain_job"

let tcdrain ch =
  check_descriptor ch;
  if Sys.win32
  then Lwt.return (Unix.tcdrain ch.fd)
  else run_job (tcdrain_job ch.fd)

external tcflush_job :
   Unix.file_descr
  -> Unix.flush_queue
  -> unit job
  = "lwt_unix_tcflush_job"

let tcflush ch q =
  check_descriptor ch;
  if Sys.win32
  then Lwt.return (Unix.tcflush ch.fd q)
  else run_job (tcflush_job ch.fd q)

external tcflow_job :
   Unix.file_descr
  -> Unix.flow_action
  -> unit job
  = "lwt_unix_tcflow_job"

let tcflow ch act =
  check_descriptor ch;
  if Sys.win32
  then Lwt.return (Unix.tcflow ch.fd act)
  else run_job (tcflow_job ch.fd act)

(* +-----------------------------------------------------------------+
   | Reading notifications                                           |
   +-----------------------------------------------------------------+ *)

type pending_batch = {ids : int array; mutable next : int}

(* Per domain: the notifications already drained from this loop's channel by
   [recv_notifications] that have not been handled yet. Kept in FIFO order so
   that if a handler raises (including a runtime exception) or calls [exit]
   (which runs [Lwt_main] exit hooks in the loop), the notifications behind it
   are not lost and stay ahead of notifications sent afterwards. Every batch in
   the queue has [next < Array.length ids]. Creating the queue does not create
   the channel. *)
let pending_slot : pending_batch Queue.t Lwt_dls.t =
  Lwt_dls.new_key Queue.create

(* Per domain: a sentinel notification used only to make this loop's channel
   readable again when its queue still has unhandled notifications. Created by
   the first drain, so before anything is queued. *)
let wakeup_slot : notification Lwt_dls.t =
  Lwt_dls.new_key (fun () -> make_notification ignore)

let wake_pending_notifications () =
  if not (Queue.is_empty (Lwt_dls.get pending_slot))
  then send_notification (Lwt_dls.get wakeup_slot)

let rec drain_pending_batches batches =
  match Queue.peek_opt batches with
  | None -> ()
  | Some batch ->
      let id = batch.ids.(batch.next) in
      batch.next <- batch.next + 1;
      if batch.next >= Array.length batch.ids then ignore (Queue.take batches);
      call_notification id;
      drain_pending_batches batches

(* Sets the forward reference declared at the top: from here on, a channel's
   event drains that channel. It runs on the domain that owns the channel. *)
let () =
  drain_notifications :=
    fun chan ->
      (* [recv_notifications] empties the buffer, so the batch is queued before
         handlers run. If a handler raises, the channel is woken up so the
         remaining notifications run the next time the loop runs. This holds
         for every exception, including one that the filter lets through: the
         loop may run again after it, if only for the exit hooks.
         [send_notification] runs before [Printexc.get_raw_backtrace] so an
         allocation failure on [Out_of_memory] cannot prevent waking the
         loop. *)
      let batches = Lwt_dls.get pending_slot in
      let wakeup = Lwt_dls.get wakeup_slot in
      let ids = recv_notifications chan in
      if Array.exists (fun id -> id <> wakeup) ids
      then Queue.add {ids; next = 0} batches;
      try drain_pending_batches batches
      with exn ->
        if not (Queue.is_empty batches) then send_notification wakeup;
        let bt = Printexc.get_raw_backtrace () in
        Printexc.raise_with_backtrace exn bt

(* +-----------------------------------------------------------------+
   | Signals                                                         |
   +-----------------------------------------------------------------+ *)

external set_signal : int -> int -> bool -> unit = "lwt_unix_set_signal"
external remove_signal : int -> int -> unit = "lwt_unix_remove_signal"
external reinstall_signal : int -> unit = "lwt_unix_reinstall_signal"
external handle_signal : int -> unit = "lwt_unix_handle_signal"

let set_signal signum notification =
  set_signal signum notification (Lwt_engine.forwards_signal signum)

(* Reports on the calling loop's subscriptions. *)
let signal_count () =
  Signal_map.fold
    (fun _signum (_notification, actions) len ->
       len + Lwt_sequence.length actions)
    (self_notif ()).signals 0

(* Subscribes this loop to the signal, if it is not already, and adds the
   handler. The C side wakes every subscribed loop. *)
let on_signal_full signum handler =
  let notif = self_notif () in
  let id = ref None in
  let _, actions =
    try Signal_map.find signum notif.signals
    with Not_found ->
      let actions = Lwt_sequence.create () in
      let notification =
        make_notification (fun () ->
          (* A handler that raises must not keep the next ones from running.
             Its exception goes to the hook, as for [Lwt.on_success]. *)
          Lwt_sequence.iter_l
            (fun f ->
               try f signum
               with exn when Lwt.Exception_filter.run exn ->
                 !Lwt.async_exception_hook exn)
            actions)
      in
      (try set_signal signum notification
       with exn when Lwt.Exception_filter.run exn ->
         stop_notification notification;
         raise exn);
      notif.signals <-
        Signal_map.add signum (notification, actions) notif.signals;
      notification, actions
  in
  (* Each handler gets its own id, so that it can disable itself. *)
  let node = Lwt_sequence.add_r (fun signum -> handler id signum) actions in
  id := Some {sh_num = signum; sh_node = node; sh_owner = Lwt_dls.self_token ()};
  id

let on_signal signum f = on_signal_full signum (fun _notification num -> f num)

let disable_signal_handler id =
  match !id with
  | None -> ()
  | Some sh -> (
      (* From its own loop only: the handler list and the subscription belong to
         that loop. *)
      check_owner sh.sh_owner;
      let notif = self_notif () in
      id := None;
      Lwt_sequence.remove sh.sh_node;
      match Signal_map.find_opt sh.sh_num notif.signals with
      | None ->
          (* The subscriptions were dropped when the domain exited. *)
          ()
      | Some (notification, actions) ->
          if Lwt_sequence.is_empty actions
          then begin
            remove_signal sh.sh_num notification;
            notif.signals <- Signal_map.remove sh.sh_num notif.signals;
            stop_notification notification
          end)

(* Sets the forward reference declared at the top: when a domain exits, it
   drops its own subscriptions, since only that domain may touch them. *)
let () =
  drop_signal_subscriptions :=
    fun () ->
      let notif = self_notif () in
      Signal_map.iter
        (fun signum (notification, _) -> remove_signal signum notification)
        notif.signals;
      notif.signals <- Signal_map.empty

(* Subscribing again would not reinstall the handler: only the first
   subscription installs it. The C side counted the subscriptions that need it,
   so it knows whether any does. *)
let reinstall_signal_handler signum =
  if Signal_map.mem signum (self_notif ()).signals then reinstall_signal signum

(* +-----------------------------------------------------------------+
   | Processes                                                       |
   +-----------------------------------------------------------------+ *)

external reset_after_fork : unit -> unit = "lwt_unix_reset_after_fork"

(* Process-wide: [fork] runs with a single domain. Kept in the order they were
   added, which is the order they run in. *)
let fork_child_hooks : (unit -> unit) list Atomic.t = Atomic.make []

let rec on_fork_child f =
  let hooks = Atomic.get fork_child_hooks in
  if not (Atomic.compare_and_set fork_child_hooks hooks (hooks @ [f]))
  then on_fork_child f

(* TODO: replace fork with something thread+domain safe *)
let fork () =
  (* The runtime refuses [Unix.fork] once any domain has been spawned, even
     after it has been joined, so [fork] needs no domain check of its own. *)
  match Unix.fork () with
  | 0 ->
      (* Let the engine handle the fork *)
      Lwt_engine.fork ();
      (* Reset threading. *)
      reset_after_fork ();
      (* Drop any notifications left from the parent's current batch. *)
      Queue.clear (Lwt_dls.get pending_slot);
      (* Reset this domain's notification channel: the inherited descriptors
         are the parent's, and so are the notifications still pending in it.
         The channel keeps its slot and generation, so that the ids made before
         the fork still name it. [fork] runs with a single domain, so there is
         no other channel. *)
      let old = Lwt_dls.get notif_slot in
      Lwt_engine.stop_event old.event;
      let fd = reset_notification_channel old.chan in
      let event =
        Lwt_engine.on_readable fd (fun _ -> !drain_notifications old.chan)
      in
      (* The child keeps the parent's job sequence, which the lines below
         empty and cancel, so its count starts again at zero. The closures of
         those jobs still refer to the old record, so a job that completes
         after all does not count down in the new one. *)
      Lwt_dls.set notif_slot {old with event; job_count = 0};
      List.iter (fun f -> f ()) (Atomic.get fork_child_hooks);
      (* Collect all pending jobs. *)
      let jobs = (self_notif ()).jobs in
      let l = Lwt_sequence.fold_l (fun (_, f) l -> f :: l) jobs [] in
      (* Remove them all. *)
      Lwt_sequence.iter_node_l Lwt_sequence.remove jobs;
      (* And cancel them all. We yield first so that if the program
         do an exec just after, it won't be executed. *)
      Lwt.on_termination (Lwt.pause ()) (fun () ->
        List.iter (fun f -> f Lwt.Canceled) l);
      0
  | pid -> pid

type process_status = Unix.process_status =
  | WEXITED of int
  | WSIGNALED of int
  | WSTOPPED of int

type wait_flag = Unix.wait_flag = WNOHANG | WUNTRACED

let has_wait4 = not Sys.win32

external stub_wait4 :
   Unix.wait_flag list
  -> int
  -> int * Unix.process_status * resource_usage
  = "lwt_unix_wait4"

let do_wait4 flags pid =
  if Sys.win32 || Lwt_config.android
  then
    let pid, status = Unix.waitpid flags pid in
    pid, status, {ru_utime = 0.0; ru_stime = 0.0}
  else stub_wait4 flags pid

(* Reports on the calling loop's waits. *)
let wait_count () = Lwt_sequence.length (self_notif ()).wait_children

(* Reaps the children this loop is waiting for, on SIGCHLD. Two loops waiting
   for any child race for whichever exits. *)
let sigchld_handler () =
  let wait_children = (self_notif ()).wait_children in
  Lwt_sequence.iter_node_l
    begin fun node ->
      let wakener, flags, pid = Lwt_sequence.get node in
      try
        let ((pid', _, _) as v) = do_wait4 flags pid in
        if pid' <> 0
        then begin
          Lwt_sequence.remove node; Lwt.wakeup wakener v
        end
      with e when Lwt.Exception_filter.run e ->
        Lwt_sequence.remove node; Lwt.wakeup_exn wakener e
    end
    wait_children

(* Per loop: each loop that waits for a child subscribes for itself. Called by
   [Lwt_main.run] on every domain, and does nothing the second time on the same
   domain. *)
(* Does nothing once the channel is retired, as no signal reaches the loop any
   more: [Lwt_main.run] calls this, and must still work in a late
   [Domain.at_exit] callback. Waiting for a child then fails instead. *)
let install_sigchld_handler () =
  let notif = self_notif () in
  if not (notif.sigchld_installed || notif.retired)
  then begin
    if not Sys.win32
    then ignore (on_signal Sys.sigchld (fun _ -> sigchld_handler ()));
    (* Set after subscribing, so that a failed subscription is tried again. *)
    notif.sigchld_installed <- true
  end

let _waitpid flags pid =
  Lwt.catch (fun () -> Lwt.return (Unix.waitpid flags pid)) Lwt.reraise

let waitpid =
  if Sys.win32
  then _waitpid
  else
    fun flags pid ->
      install_sigchld_handler ();
      if List.mem Unix.WNOHANG flags
      then _waitpid flags pid
      else
        let flags = Unix.WNOHANG :: flags in
        _waitpid flags pid >>= fun ((pid', _) as res) ->
        if pid' <> 0
        then Lwt.return res
        else begin
          let res, w = Lwt.task () in
          let node =
            Lwt_sequence.add_l (w, flags, pid) (live_notif ()).wait_children
          in
          Lwt.on_cancel res (fun _ -> Lwt_sequence.remove node);
          res >>= fun (pid, status, _) -> Lwt.return (pid, status)
        end

let wait4 flags pid =
  install_sigchld_handler ();
  if Sys.win32 || Lwt_config.android
  then Lwt.return (do_wait4 flags pid)
  else if List.mem Unix.WNOHANG flags
  then Lwt.return (do_wait4 flags pid)
  else
    let flags = Unix.WNOHANG :: flags in
    let ((pid', _, _) as res) = do_wait4 flags pid in
    if pid' <> 0
    then Lwt.return res
    else begin
      let res, w = Lwt.task () in
      let node =
        Lwt_sequence.add_l (w, flags, pid) (live_notif ()).wait_children
      in
      Lwt.on_cancel res (fun _ -> Lwt_sequence.remove node);
      res
    end

let wait () = waitpid [] (-1)

external system_job : string -> int job = "lwt_unix_system_job"

let system cmd =
  if Sys.win32
  then
    run_job (system_job ("cmd.exe /c " ^ cmd)) >>= fun code ->
    Lwt.return (Unix.WEXITED code)
  else
    match fork () with
    | 0 ->
      begin try Unix.execv "/bin/sh" [|"/bin/sh"; "-c"; cmd|]
      with _ ->
        (* Do not run at_exit hooks *)
        Unix._exit 127
      end
    | id -> waitpid [] id >|= snd

(* +-----------------------------------------------------------------+
   | Misc                                                            |
   +-----------------------------------------------------------------+ *)

let handle_unix_error f x =
  Lwt.catch
    (fun () -> f x)
    (fun exn -> Unix.handle_unix_error (fun () -> raise exn) ())

(* +-----------------------------------------------------------------+
   | System thread pool                                              |
   +-----------------------------------------------------------------+ *)

[@@@ocaml.warning "-3"]

external pool_size : unit -> int = "lwt_unix_pool_size" "noalloc"
external set_pool_size : int -> unit = "lwt_unix_set_pool_size" "noalloc"
external thread_count : unit -> int = "lwt_unix_thread_count" "noalloc"

external thread_waiting_count :
   unit
  -> int
  = "lwt_unix_thread_waiting_count" "noalloc"

[@@@ocaml.warning "+3"]

(* +-----------------------------------------------------------------+
   | CPUs                                                            |
   +-----------------------------------------------------------------+ *)

external get_cpu : unit -> int = "lwt_unix_get_cpu"
external stub_get_affinity : int -> int list = "lwt_unix_get_affinity"
external stub_set_affinity : int -> int list -> unit = "lwt_unix_set_affinity"

let get_affinity ?(pid = 0) () = stub_get_affinity pid
let set_affinity ?(pid = 0) l = stub_set_affinity pid l

(* +-----------------------------------------------------------------+
   | Error printing                                                  |
   +-----------------------------------------------------------------+ *)

let () =
  Printexc.register_printer (function
    | Unix.Unix_error (error, func, arg) ->
        let error =
          match error with
          | Unix.E2BIG -> "E2BIG"
          | Unix.EACCES -> "EACCES"
          | Unix.EAGAIN -> "EAGAIN"
          | Unix.EBADF -> "EBADF"
          | Unix.EBUSY -> "EBUSY"
          | Unix.ECHILD -> "ECHILD"
          | Unix.EDEADLK -> "EDEADLK"
          | Unix.EDOM -> "EDOM"
          | Unix.EEXIST -> "EEXIST"
          | Unix.EFAULT -> "EFAULT"
          | Unix.EFBIG -> "EFBIG"
          | Unix.EINTR -> "EINTR"
          | Unix.EINVAL -> "EINVAL"
          | Unix.EIO -> "EIO"
          | Unix.EISDIR -> "EISDIR"
          | Unix.EMFILE -> "EMFILE"
          | Unix.EMLINK -> "EMLINK"
          | Unix.ENAMETOOLONG -> "ENAMETOOLONG"
          | Unix.ENFILE -> "ENFILE"
          | Unix.ENODEV -> "ENODEV"
          | Unix.ENOENT -> "ENOENT"
          | Unix.ENOEXEC -> "ENOEXEC"
          | Unix.ENOLCK -> "ENOLCK"
          | Unix.ENOMEM -> "ENOMEM"
          | Unix.ENOSPC -> "ENOSPC"
          | Unix.ENOSYS -> "ENOSYS"
          | Unix.ENOTDIR -> "ENOTDIR"
          | Unix.ENOTEMPTY -> "ENOTEMPTY"
          | Unix.ENOTTY -> "ENOTTY"
          | Unix.ENXIO -> "ENXIO"
          | Unix.EPERM -> "EPERM"
          | Unix.EPIPE -> "EPIPE"
          | Unix.ERANGE -> "ERANGE"
          | Unix.EROFS -> "EROFS"
          | Unix.ESPIPE -> "ESPIPE"
          | Unix.ESRCH -> "ESRCH"
          | Unix.EXDEV -> "EXDEV"
          | Unix.EWOULDBLOCK -> "EWOULDBLOCK"
          | Unix.EINPROGRESS -> "EINPROGRESS"
          | Unix.EALREADY -> "EALREADY"
          | Unix.ENOTSOCK -> "ENOTSOCK"
          | Unix.EDESTADDRREQ -> "EDESTADDRREQ"
          | Unix.EMSGSIZE -> "EMSGSIZE"
          | Unix.EPROTOTYPE -> "EPROTOTYPE"
          | Unix.ENOPROTOOPT -> "ENOPROTOOPT"
          | Unix.EPROTONOSUPPORT -> "EPROTONOSUPPORT"
          | Unix.ESOCKTNOSUPPORT -> "ESOCKTNOSUPPORT"
          | Unix.EOPNOTSUPP -> "EOPNOTSUPP"
          | Unix.EPFNOSUPPORT -> "EPFNOSUPPORT"
          | Unix.EAFNOSUPPORT -> "EAFNOSUPPORT"
          | Unix.EADDRINUSE -> "EADDRINUSE"
          | Unix.EADDRNOTAVAIL -> "EADDRNOTAVAIL"
          | Unix.ENETDOWN -> "ENETDOWN"
          | Unix.ENETUNREACH -> "ENETUNREACH"
          | Unix.ENETRESET -> "ENETRESET"
          | Unix.ECONNABORTED -> "ECONNABORTED"
          | Unix.ECONNRESET -> "ECONNRESET"
          | Unix.ENOBUFS -> "ENOBUFS"
          | Unix.EISCONN -> "EISCONN"
          | Unix.ENOTCONN -> "ENOTCONN"
          | Unix.ESHUTDOWN -> "ESHUTDOWN"
          | Unix.ETOOMANYREFS -> "ETOOMANYREFS"
          | Unix.ETIMEDOUT -> "ETIMEDOUT"
          | Unix.ECONNREFUSED -> "ECONNREFUSED"
          | Unix.EHOSTDOWN -> "EHOSTDOWN"
          | Unix.EHOSTUNREACH -> "EHOSTUNREACH"
          | Unix.ELOOP -> "ELOOP"
          | Unix.EOVERFLOW -> "EOVERFLOW"
          | Unix.EUNKNOWNERR n -> Printf.sprintf "EUNKNOWNERR %d" n
        in
        Some (Printf.sprintf "Unix.Unix_error(Unix.%s, %S, %S)" error func arg)
    | _ -> None)

module Versioned = struct
  let bind_1 ch addr = check_descriptor ch; Unix.bind ch.fd addr
  let bind_2 = bind
  let recv_msg_2 = recv_msg
  let send_msg_2 = send_msg
end

let write_job_count_runtimte_event () =
  Lwt_rte.emit_job_count (self_notif ()).job_count
