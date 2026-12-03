(* This file is part of Lwt, released under the MIT license. See LICENSE.md for
   details, or visit https://github.com/ocsigen/lwt/blob/master/LICENSE.md. *)

open Lwt.Infix
open Test

let state_is = Lwt.debug_state_is

let suite =
  suite "lwt_mvar"
    [ test "basic take" begin fun () ->
          let x = Lwt_mvar.create 0 in
          let y = Lwt_mvar.take x in
          state_is (Lwt.Return 0) y
        end
    ; test "take_available (full)" begin fun () ->
          let x = Lwt_mvar.create 0 in
          let y = Lwt_mvar.take_available x in
          Lwt.return (y = Some 0)
        end
    ; test "take_available (empty)" begin fun () ->
          let x = Lwt_mvar.create_empty () in
          let y = Lwt_mvar.take_available x in
          Lwt.return (y = None)
        end
    ; test "take_available (twice)" begin fun () ->
          let x = Lwt_mvar.create 0 in
          let (_ : int option) = Lwt_mvar.take_available x in
          let y = Lwt_mvar.take_available x in
          Lwt.return (y = None)
        end
    ; test "is_empty (full)" begin fun () ->
          let x = Lwt_mvar.create 0 in
          let y = Lwt_mvar.is_empty x in
          Lwt.return (not y)
        end
    ; test "is_empty (empty)" begin fun () ->
          let x = Lwt_mvar.create_empty () in
          let y = Lwt_mvar.is_empty x in
          Lwt.return y
        end
    ; test "blocking put" begin fun () ->
          let x = Lwt_mvar.create 0 in
          let y = Lwt_mvar.put x 1 in
          Lwt.return (Lwt.state y = Lwt.Sleep)
        end
    ; test "put-take" begin fun () ->
          let x = Lwt_mvar.create_empty () in
          let _ = Lwt_mvar.put x 0 in
          let y = Lwt_mvar.take x in
          state_is (Lwt.Return 0) y
        end
    ; test "take-put" begin fun () ->
          let x = Lwt_mvar.create 0 in
          let _ = Lwt_mvar.take x in
          let y = Lwt_mvar.put x 1 in
          state_is (Lwt.Return ()) y
        end
    ; test "enqueued writer" begin fun () ->
          let x = Lwt_mvar.create 1 in
          let y = Lwt_mvar.put x 2 in
          let z = Lwt_mvar.take x in
          state_is (Lwt.Return ()) y >>= fun y_correct ->
          state_is (Lwt.Return 1) z >>= fun z_correct ->
          Lwt.return (y_correct && z_correct)
        end
    ; test "writer cancellation" begin fun () ->
          let y = Lwt_mvar.create 1 in
          let r1 = Lwt_mvar.put y 2 in
          Lwt.cancel r1;
          Lwt.return
            (Lwt.state (Lwt_mvar.take y) = Lwt.Return 1
            && Lwt.state (Lwt_mvar.take y) = Lwt.Sleep)
        end
    ; test "a canceled reader is not handed the value of a put" begin fun () ->
          (* The value is put by a callback run by the cancel that cancels the
             reader: of the reader itself, or of another promise canceled with
             it. The reader must have left the queue by then, or the value is
             handed to it in vain, and lost. *)
          let kept_by_put cancel_with =
            let mvar = Lwt_mvar.create_empty () in
            let reader = Lwt_mvar.take mvar in
            cancel_with reader (fun () -> ignore (Lwt_mvar.put mvar 5));
            Lwt_mvar.take_available mvar = Some 5
          in
          let with_another order reader put =
            let a, _ = Lwt.task () in
            Lwt.on_cancel a put;
            Lwt.cancel (Lwt.join (order (Lwt.map ignore reader) a))
          in
          let by_itself reader put =
            Lwt.on_cancel reader put; Lwt.cancel reader
          in
          Lwt.return
            (kept_by_put (with_another (fun r a -> [r; a]))
            && kept_by_put (with_another (fun r a -> [a; r]))
            && kept_by_put by_itself)
        end ]
