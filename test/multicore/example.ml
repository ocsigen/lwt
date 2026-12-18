(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

(* A program in the style of the examples of the documentation: producer
   loops, one per domain, feed a bounded channel; workers do the expensive
   part; a service owns a table; and the main loop aggregates. Every promise
   is local. What crosses domains is integers and functions. Needs other
   domains, hence OCaml 5. *)

open Lwt.Syntax

let failures = ref 0

let check name b =
  if not b
  then (
    Printf.eprintf "FAILED: %s\n" name;
    incr failures)

(* The expensive part, kept simple: some costly work that the caller wants
   off its loop. *)
let digest n =
  let rec go acc i = if i = 0 then acc else go ((acc * 31) + i) (i - 1) in
  go n 2000

let items = 60

(* A bounded channel from the producers to the main loop: capacity 8, so that
   producers wait rather than fill the memory if the main loop falls
   behind. *)
let work : int Lwt_multicore.Channel.t =
  Lwt_multicore.Channel.create ~capacity:8

(* Runs on the loop of a producer, and pushes its share. *)
let produce lo hi () =
  let rec go i =
    if i > hi
    then Lwt.return_unit
    else
      let* () = Lwt_multicore.Channel.push work i in
      go (i + 1)
  in
  go lo

(* Takes, digests on the workers, and stores through the service, until it
   has seen every item. *)
let consume workers store =
  let rec go seen =
    if seen >= items
    then Lwt.return seen
    else
      let* n = Lwt_multicore.Channel.take work in
      match n with
      | None -> Lwt.return seen
      | Some n ->
          let* d = Lwt_multicore.Workers.detach workers digest n in
          let* stored = Lwt_multicore.Service.call store (n, d) in
          go stored
  in
  go 0

let () =
  (* One domain owns a table. Nobody else touches it while the service runs,
     so it needs no lock. The test reads it once the service has stopped. *)
  let table = Hashtbl.create 16 in
  let total =
    Lwt_main.run
      ( Lwt_multicore.Workers.with_workers ~domains:2 @@ fun workers ->
        Lwt_multicore.Service.with_service
          ~init:(fun () -> Lwt.return table)
          (fun table (k, v) ->
             Hashtbl.replace table k v;
             Lwt.return (Hashtbl.length table))
        @@ fun store ->
        (* Two producers, each with its own loop. *)
        Lwt_multicore.Loop.with_loop @@ fun l1 ->
        Lwt_multicore.Loop.with_loop @@ fun l2 ->
        let producers =
          Lwt.join
            [ Lwt_multicore.Loop.call l1 (produce 1 (items / 2))
            ; Lwt_multicore.Loop.call l2 (produce ((items / 2) + 1) items) ]
        in
        let+ (), total = Lwt.both producers (consume workers store) in
        total )
  in
  check "every item went through the whole pipeline" (total = items);
  check "the service's table holds them all" (Hashtbl.length table = items);
  check "and the digests are the right ones"
    (Hashtbl.fold (fun k v ok -> ok && v = digest k) table true);
  if !failures > 0 then exit 1;
  print_endline "worked example: producers, workers, service: ok"

(* The code of the examples of the documentation, type-checked only. *)
let _first_example serve =
  let main () =
    let rec run n =
      if n = 0
      then serve ()
      else
        Lwt_multicore.Loop.with_loop (fun loop ->
          Lwt.join [Lwt_multicore.Loop.call loop serve; run (n - 1)])
    in
    Lwt_main.run (run (Domain.recommended_domain_count () - 1))
  in
  main

let _second_example ~open_db ~close_db ~find ~parse ~respond ~hash ~serve =
  let handle db workers request =
    let* key = parse request in
    let* value = Lwt_multicore.Service.call db key in
    let* digest = Lwt_multicore.Workers.detach workers hash value in
    respond digest
  in
  let main () =
    Lwt_main.run
      ( Lwt_multicore.Workers.with_workers @@ fun workers ->
        Lwt_multicore.Service.with_service ~init:open_db ~dispose:close_db
          (fun conn key -> find conn key)
        @@ fun db -> serve (handle db workers) )
  in
  main
