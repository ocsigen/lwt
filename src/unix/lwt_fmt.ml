(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

open Lwt.Infix

[@@@alert "-trespassing"]

module Lwt_dls = Lwt_dls

[@@@alert "+trespassing"]

(* A formatter queues what it prints, so it belongs to one domain, as the
   channel it prints to does. *)
type one = {commit : unit -> unit Lwt.t; fmt : Format.formatter}

(* [Per_domain] is for [stdout] and [stderr], which stand for one formatter per
   domain, like the channels they print to (see [Lwt_io.stdout]). *)
type formatter = One of one | Per_domain of one Lwt_dls.t

(* The formatter of the calling domain. A [formatter] has no field to print
   with: this is the only way to reach one. *)
let[@inline] resolve = function One f -> f | Per_domain key -> Lwt_dls.get key
let write_pending ppft = (resolve ppft).commit ()

let flush ppft =
  let f = resolve ppft in
  Format.pp_print_flush f.fmt ();
  f.commit ()

let make_formatter ~commit ~fmt () = One {commit; fmt}
let get_formatter x = (resolve x).fmt

(** Stream formatter *)

type order = String of string * int * int | Flush

let make_stream () =
  let stream, push = Lwt_stream.create () in
  let out_string s i j = push @@ Some (String (s, i, j))
  and flush () = push @@ Some Flush in
  let fmt = Format.make_formatter out_string flush in
  (* Through [Lwt_gc], which runs the function on the loop that registered it:
     a plain finalizer may run on another domain once this one has gone, and
     pushing to the stream from there would raise inside the finalizer. *)
  Lwt_gc.finalise (fun _ -> push None; Lwt.return_unit) fmt;
  let commit () = Lwt.return_unit in
  stream, make_formatter ~commit ~fmt ()

(** Channel formatter *)

let write_order oc = function
  | String (s, i, j) -> Lwt_io.write_from_string_exactly oc s i j
  | Flush -> Lwt_io.flush oc

let rec write_orders oc queue =
  if Queue.is_empty queue
  then Lwt.return_unit
  else
    let o = Queue.pop queue in
    write_order oc o >>= fun () -> write_orders oc queue

let one_of_channel oc =
  let q = Queue.create () in
  let out_string s i j = Queue.push (String (s, i, j)) q
  and flush () = Queue.push Flush q in
  let fmt = Format.make_formatter out_string flush in
  let commit () = write_orders oc q in
  {commit; fmt}

let of_channel oc = One (one_of_channel oc)

(** Printing functions *)

let kfprintf k ppft fmt =
  let f = resolve ppft in
  Format.kfprintf (fun _ppf -> k ppft @@ f.commit ()) f.fmt fmt

let ikfprintf k ppft fmt =
  let f = resolve ppft in
  Format.ikfprintf (fun _ppf -> k ppft @@ Lwt.return_unit) f.fmt fmt

let fprintf ppft fmt = kfprintf (fun _ t -> t) ppft fmt
let ifprintf ppft fmt = ikfprintf (fun _ t -> t) ppft fmt

let per_domain_formatter oc =
  Per_domain (Lwt_dls.new_key (fun () -> one_of_channel oc))

let stdout = per_domain_formatter Lwt_io.stdout
let stderr = per_domain_formatter Lwt_io.stderr
let printf fmt = fprintf stdout fmt
let eprintf fmt = fprintf stderr fmt
