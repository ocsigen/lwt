(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Workers created with [~run]: the jobs run on a pool given by the program
   instead of on domains of their own. The runners here are an inline one, a
   thread per task, a small pool of domains, a manual one whose tasks the test
   runs, one that refuses tasks, and one that raises after running them.
   Needs other domains, hence OCaml 5. *)

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* A hang ends the test: SIGALRM kills it. *)
let watchdog seconds = ignore (Unix.alarm seconds)

let outcome p =
  Lwt_main.run
    (Lwt.catch
       (fun () -> Lwt.map (fun v -> Ok v) p)
       (fun e -> Lwt.return (Error e)))

(* A pool of domains taking tasks from one queue, as Moonpool would. *)
module Domain_pool = struct
  type t =
    { mutex : Mutex.t
    ; cond : Condition.t
    ; tasks : (unit -> unit) Queue.t
    ; mutable closed : bool
    ; mutable domains : unit Domain.t list
    ; raised : exn list Atomic.t  (* The exceptions of the tasks. *) }

  let create n =
    let t =
      { mutex = Mutex.create ()
      ; cond = Condition.create ()
      ; tasks = Queue.create ()
      ; closed = false
      ; domains = []
      ; raised = Atomic.make [] }
    in
    let rec work () =
      Mutex.lock t.mutex;
      while Queue.is_empty t.tasks && not t.closed do
        Condition.wait t.cond t.mutex
      done;
      match Queue.take_opt t.tasks with
      | None -> Mutex.unlock t.mutex
      | Some task ->
          Mutex.unlock t.mutex;
          (try task ()
           with e ->
             let rec add () =
               let l = Atomic.get t.raised in
               if not (Atomic.compare_and_set t.raised l (e :: l)) then add ()
             in
             add ());
          work ()
    in
    t.domains <- List.init n (fun _ -> Domain.spawn work);
    t

  let run t task =
    Mutex.lock t.mutex;
    if t.closed
    then (
      Mutex.unlock t.mutex;
      raise Exit);
    Queue.push task t.tasks;
    Condition.signal t.cond;
    Mutex.unlock t.mutex

  let shutdown t =
    Mutex.lock t.mutex;
    t.closed <- true;
    Condition.broadcast t.cond;
    Mutex.unlock t.mutex;
    List.iter Domain.join t.domains
end

(* Keeps the tasks, for the test to run them. *)
module Manual = struct
  let create () = Queue.create ()
  let run q task = Queue.push task q
  let run_one q = (Queue.pop q) ()
end

let () =
  watchdog 20;
  let open Lwt_multicore in
  check "run with domains is refused"
    (match Workers.create ~domains:1 ~run:(fun f -> f ()) () with
    | _ -> false
    | exception Invalid_argument _ -> true);
  (* Inline: the job runs inside [detach]. *)
  let workers = Workers.create ~run:(fun f -> f ()) () in
  check "inline: a value comes back"
    (outcome (Workers.detach workers (fun x -> x + 1) 41) = Ok 42);
  check "inline: an exception becomes a rejection"
    (outcome (Workers.detach workers (fun () -> raise Exit) ()) = Error Exit);
  check "inline: a fatal exception rejects its call"
    (outcome (Workers.detach workers (fun () -> raise Stack_overflow) ())
    = Error Stack_overflow);
  check "inline: later jobs still run after a fatal exception"
    (outcome (Workers.detach workers (fun x -> x * 2) 21) = Ok 42);
  check "inline: stop rejects with the fatal exception"
    (outcome (Workers.stop workers) = Error Stack_overflow);
  check "inline: detach after stop is rejected with Stopped"
    (outcome (Workers.detach workers (fun () -> ()) ()) = Error Stopped);
  (* A thread per task, on this domain: the result is posted to the loop. *)
  let workers =
    Workers.create ~capacity:4 ~run:(fun f -> ignore (Thread.create f ())) ()
  in
  let results =
    outcome
      (Lwt_list.map_p
         (fun i -> Workers.detach workers (fun x -> x * x) i)
         (List.init 50 Fun.id))
  in
  check "threads: all jobs answered"
    (results = Ok (List.init 50 (fun i -> i * i)));
  check "threads: stop resolves" (outcome (Workers.stop workers) = Ok ());
  (* A pool of domains; stop waits for the jobs given to the pool. *)
  let pool = Domain_pool.create 2 in
  let workers = Workers.create ~run:(Domain_pool.run pool) () in
  let here = Domain.self () in
  check "domains: the job runs on another domain"
    (outcome (Workers.detach workers (fun () -> Domain.self () <> here) ())
    = Ok true);
  let release = Atomic.make false and finished = Atomic.make false in
  let started = Atomic.make false in
  let long =
    Workers.detach workers
      (fun () ->
         Atomic.set started true;
         while not (Atomic.get release) do
           Domain.cpu_relax ()
         done;
         Atomic.set finished true)
      ()
  in
  while not (Atomic.get started) do
    Domain.cpu_relax ()
  done;
  let stopped = Workers.stop workers in
  Lwt_main.run (Lwt_unix.sleep 0.05);
  check "domains: stop waits for a running job" (Lwt.is_sleeping stopped);
  check "domains: is_stopped once stop is called" (Workers.is_stopped workers);
  Atomic.set release true;
  check "domains: stop resolves once the job is done"
    (outcome stopped = Ok () && Atomic.get finished);
  check "domains: the running job is answered" (outcome long = Ok ());
  let workers = Workers.create ~run:(Domain_pool.run pool) () in
  check "domains: a fatal exception rejects its call"
    (outcome (Workers.detach workers (fun () -> raise Stack_overflow) ())
    = Error Stack_overflow);
  check "domains: later jobs still run after a fatal exception"
    (outcome (Workers.detach workers (fun x -> x + 1) 41) = Ok 42);
  check "domains: stop rejects with the fatal exception"
    (outcome (Workers.stop workers) = Error Stack_overflow);
  check "domains: the pool sees the fatal exception once"
    (Atomic.get pool.raised = [Stack_overflow]);
  check "domains: stop does not stop the pool"
    (Lwt_main.run
       (Workers.with_workers ~run:(Domain_pool.run pool) (fun w ->
          Workers.detach w (fun x -> x + 1) 41))
    = 42);
  Domain_pool.shutdown pool;
  (* Manual: room, try_detach, cancellation, and stop with queued jobs. *)
  let tasks = Manual.create () in
  let workers = Workers.create ~capacity:1 ~run:(Manual.run tasks) () in
  let ran = Atomic.make 0 in
  let job () = Atomic.incr ran in
  let first = Workers.detach workers job () in
  check "manual: a task is given for each job" (Queue.length tasks = 1);
  check "manual: queue_length counts the job not yet taken"
    (Workers.queue_length workers = 1);
  check "manual: try_detach returns `Full when the queue is full"
    (match Workers.try_detach workers job () with
    | `Full -> true
    | `Ok _ | `Stopped -> false);
  let second = Workers.detach workers job () in
  check "manual: a detach waits for room" (Queue.length tasks = 1);
  Manual.run_one tasks;
  check "manual: the first job is answered" (outcome first = Ok ());
  Lwt_main.run (Lwt.pause ());
  check "manual: the waiting job is queued once there is room"
    (Queue.length tasks = 1 && Workers.queue_length workers = 1);
  Lwt.cancel second;
  Manual.run_one tasks;
  check "manual: a job canceled before it starts does not run"
    (Atomic.get ran = 1);
  let third = Workers.detach workers job () in
  let stopped = Workers.stop workers in
  check "manual: stop waits for a queued job" (Lwt.is_sleeping stopped);
  Manual.run_one tasks;
  check "manual: a queued job runs after stop" (outcome third = Ok ());
  check "manual: stop resolves once the queue is empty"
    (outcome stopped = Ok ());
  check "manual: try_detach after stop returns `Stopped"
    (match Workers.try_detach workers job () with
    | `Stopped -> true
    | `Ok _ | `Full -> false);
  (* A runner that refuses tasks, as a pool shut down does. *)
  let workers = Workers.create ~run:(fun _ -> raise Exit) () in
  check "refused: the call is rejected with Stopped"
    (outcome (Workers.detach workers (fun () -> ()) ()) = Error Stopped);
  check "refused: the workers are stopped" (Workers.is_stopped workers);
  check "refused: a later call is rejected with Stopped"
    (outcome (Workers.detach workers (fun () -> ()) ()) = Error Stopped);
  check "refused: stop rejects with the exception of run"
    (outcome (Workers.stop workers) = Error Exit);
  let workers = Workers.create ~run:(fun _ -> raise Exit) () in
  check "refused: try_detach gives a call rejected with Stopped"
    (match Workers.try_detach workers (fun () -> ()) () with
    | `Ok p -> outcome p = Error Stopped
    | `Full | `Stopped -> false);
  check "refused: a later try_detach returns `Stopped"
    (match Workers.try_detach workers (fun () -> ()) () with
    | `Stopped -> true
    | `Ok _ | `Full -> false);
  (* A runner that keeps the tasks, then refuses one: the call whose task was
     refused is rejected, and the jobs already given to the pool run. *)
  let tasks = Manual.create () and refuse = ref false in
  let run task = if !refuse then raise Exit else Manual.run tasks task in
  let workers = Workers.create ~run () in
  let first = Workers.detach workers (fun () -> 1) () in
  refuse := true;
  let second = Workers.detach workers (fun () -> 2) () in
  check "refused later: the refused call is rejected with Stopped"
    (outcome second = Error Stopped);
  check "refused later: the job given to the pool waits for its task"
    (Lwt.is_sleeping first);
  Manual.run_one tasks;
  check "refused later: the job given to the pool runs" (outcome first = Ok 1);
  check "refused later: stop rejects with the exception of run"
    (outcome (Workers.stop workers) = Error Exit);
  (* Refused while callers wait for room: they are rejected with Stopped. *)
  let tasks = Manual.create () and refuse = ref false in
  let run task = if !refuse then raise Exit else Manual.run tasks task in
  let workers = Workers.create ~capacity:1 ~run () in
  let first = Workers.detach workers (fun () -> 1) () in
  let second = Workers.detach workers (fun () -> 2) () in
  let third = Workers.detach workers (fun () -> 3) () in
  refuse := true;
  Manual.run_one tasks;
  check "refused with waiters: the queued job runs" (outcome first = Ok 1);
  check "refused with waiters: the woken caller is refused"
    (outcome second = Error Stopped);
  check "refused with waiters: the waiting caller is rejected"
    (outcome third = Error Stopped);
  check "refused with waiters: stop rejects with the exception of run"
    (outcome (Workers.stop workers) = Error Exit);
  (* A runner that raises after running the task. *)
  let workers =
    Workers.create
      ~run:(fun task ->
        task ();
        raise Not_found)
      ()
  in
  check "raises after: the job is answered"
    (outcome (Workers.detach workers (fun x -> x + 1) 41) = Ok 42);
  check "raises after: the workers are not stopped"
    (not (Workers.is_stopped workers));
  check "raises after: stop rejects with the exception of run"
    (outcome (Workers.stop workers) = Error Not_found);
  (* stop rejects with the first exception recorded. *)
  let refuse = ref false in
  let workers =
    Workers.create ~run:(fun task -> if !refuse then raise Exit else task ()) ()
  in
  check "first failure: a fatal exception rejects its call"
    (outcome (Workers.detach workers (fun () -> raise Stack_overflow) ())
    = Error Stack_overflow);
  refuse := true;
  check "first failure: a refused call is rejected with Stopped"
    (outcome (Workers.detach workers (fun () -> ()) ()) = Error Stopped);
  check "first failure: stop rejects with the first exception"
    (outcome (Workers.stop workers) = Error Stack_overflow);
  if !failures > 0 then exit 1;
  print_endline "workers on a given runner: ok"
