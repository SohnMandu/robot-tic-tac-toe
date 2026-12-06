(*-------------------------------------
  Unit Test for Robot commands
-------------------------------------*)
open Globals

module TestCommand = struct
    module Vect  = Vector.VectImpl
    module Basis = Basis.BasisImpl (Vect)
    module Board = Board.BoardImpl
    module Pose  = Pose.PoseImpl (Vect) (Basis) (Board)
    module MockDrawer: Idrawer.IDrawer = struct
      let open_graph () = ()
      let close_graph () = ()
      let delay sec = ()
      let draw b_camera pose board = ()
      let set_players o x = ()
      let set_status m msg = ()
      let set_result m msg = ()
      let wait_key () = 'q'
    end
    module Command = Command.CommandImpl (Pose) (MockDrawer) (Board)

    (*unit test*)
    let test () =
        let open Board in
        let board = [   mark_n; mark_n; mark_n;
                        mark_n; mark_n; mark_n;
                        mark_n; mark_n; mark_n;
                        mark_o (*9*); mark_x (*10*)] in
        let ipose = (0., 0., 0., 0., mark_n) in
        Printf.printf("----------------------------------------\n");
        Printf.printf("test command...\n");
        (ipose, board)  |> fun (p, b) ->  Command.mark gb_basis (p, b) mark_x 0
                        |> fun (p, b) ->  Command.mark gb_basis (p, b) mark_o 2
                        |> fun (p, b) ->  Command.mark gb_basis (p, b) mark_x 1
                        |> fun (p, b) ->
                            assert(mark_x = get_mark b 0);
                            assert(mark_o = get_mark b 2);
                            assert(mark_x = get_mark b 1);
                            assert(mark_n = get_mark b 3);
                            (*the supplies are refilled*)
                            assert(mark_o = get_mark b 9);
                            assert(mark_x = get_mark b 10);
                            (*the robot ends at rest, holding nothing*)
                            List.iter (fun j ->
                                assert(equ (Pose.get_pose Pose.rest j) (Pose.get_pose p j)))
                                ["base"; "arm1"; "arm2"; "finger"; "mark"];
        Printf.printf("test command done\n")
end
let _ = TestCommand.test ()
