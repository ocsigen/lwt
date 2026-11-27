(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* Two producers and three consumers on their own domains, canceling their
   pushes and takes at random, on a rendezvous channel and on small bounded
   ones: every item is taken exactly once, and nothing hangs. Needs other
   domains, hence OCaml 5. *)

open Lwt.Infix

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* A hang ends the test: SIGALRM kills it. *)
let watchdog seconds = ignore (Unix.alarm seconds)
let items = 3000
let producers = 2
let consumers = 3

(* Cancels [p] at once, after a pause, or not at all. *)
let maybe_cancel st p =
  match Random.State.int st 4 with
  | 0 -> Lwt.cancel p
  | 1 -> Lwt.async (fun () -> Lwt.pause () >|= fun () -> Lwt.cancel p)
  | _ -> ()

let run ~capacity =
  let open Lwt_multicore in
  let ch = Channel.create ~capacity in
  let producer k =
    Domain.spawn (fun () ->
      let st = Random.State.make [|capacity; k|] in
      Lwt_main.run
        (let rec go i =
           if i = items
           then Lwt.return_unit
           else
             let p = Channel.push ch ((k * items) + i) in
             maybe_cancel st p;
             Lwt.try_bind
               (fun () -> p)
               (fun () -> go (i + 1))
               (function
                 | Lwt.Canceled -> Lwt.pause () >>= fun () -> go i
                 | e -> Lwt.fail e)
         in
         go 0))
  in
  let seen = Array.init (producers * items) (fun _ -> Atomic.make 0) in
  let taken = Atomic.make 0 in
  let consumer k =
    Domain.spawn (fun () ->
      let st = Random.State.make [|capacity; 100 + k|] in
      Lwt_main.run
        (let rec go () =
           let p = Channel.take ch in
           maybe_cancel st p;
           Lwt.try_bind
             (fun () -> p)
             (function
               | None -> Lwt.return_unit
               | Some v ->
                   Atomic.incr seen.(v);
                   Atomic.incr taken;
                   go ())
             (function Lwt.Canceled -> Lwt.pause () >>= go | e -> Lwt.fail e)
         in
         go ()))
  in
  let ps = List.init producers producer in
  let cs = List.init consumers consumer in
  List.iter Domain.join ps;
  (* Every push has succeeded: wait for the consumers to take the items, then
     close the channel so that they stop. *)
  while Atomic.get taken < producers * items do
    Unix.sleepf 0.001
  done;
  Channel.close ch;
  List.iter Domain.join cs;
  check
    (Printf.sprintf "capacity %d: every item taken exactly once" capacity)
    (Array.for_all (fun n -> Atomic.get n = 1) seen);
  check
    (Printf.sprintf "capacity %d: the channel is empty" capacity)
    (Channel.length ch = 0)

let () =
  watchdog 60;
  List.iter (fun capacity -> run ~capacity) [0; 1; 3];
  if !failures > 0 then exit 1;
  print_endline "channel stress: ok"
