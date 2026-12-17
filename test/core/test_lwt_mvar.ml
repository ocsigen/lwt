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
    ; test "a canceled writer's value does not enter the mvar" begin fun () ->
          (* The mvar is emptied by an on_cancel callback: of a promise canceled
             along with the writer, in either order, or of the writer itself.
             The writer was canceled, so its value must not take the freed
             place. Today the [a; w] order does not show the bug, since cancel
             runs the callbacks in reverse order. It guards against a change of
             that order. *)
          let emptied_by_on_cancel cancel_with =
            let mvar = Lwt_mvar.create 1 in
            let writer = Lwt_mvar.put mvar 2 in
            cancel_with writer (fun () -> ignore (Lwt_mvar.take_available mvar));
            Lwt_mvar.is_empty mvar
          in
          let with_another order writer empty =
            let a, _ = Lwt.task () in
            Lwt.on_cancel a empty;
            Lwt.cancel (Lwt.join (order writer a))
          in
          let by_itself writer empty =
            Lwt.on_cancel writer empty; Lwt.cancel writer
          in
          Lwt.return
            (emptied_by_on_cancel (with_another (fun w a -> [w; a]))
            && emptied_by_on_cancel (with_another (fun w a -> [a; w]))
            && emptied_by_on_cancel by_itself)
        end
    ; test "a timeout on two jobs that use an mvar as a lock leaves it free"
        begin fun () ->
          (* The mvar is a lock: full means taken. A timeout cancels a job that
             holds the lock and a job that waits for it. The finalizer of the
             holder empties the mvar during the cancel. The lock must then be
             free, in either order. *)
          let with_lock lock f =
            Lwt_mvar.put lock () >>= fun () ->
            Lwt.finalize f (fun () ->
              ignore (Lwt_mvar.take_available lock);
              Lwt.return_unit)
          in
          let free_after_timeout order =
            let lock = Lwt_mvar.create_empty () in
            let work, _ = Lwt.task () in
            let holder = with_lock lock (fun () -> work) in
            let waiter = with_lock lock (fun () -> Lwt.return_unit) in
            let timeout, fire = Lwt.task () in
            let jobs = Lwt.pick [timeout; Lwt.join (order holder waiter)] in
            Lwt.wakeup fire ();
            Lwt.state jobs = Lwt.Return () && Lwt_mvar.is_empty lock
          in
          Lwt.return
            (free_after_timeout (fun h w -> [h; w])
            && free_after_timeout (fun h w -> [w; h]))
        end ]
