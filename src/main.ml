(*-------------------------------------
  Main: wires the modules together and runs a game
-------------------------------------*)
open Globals

module Vect     = Vector.VectImpl
module Basis    = Basis.BasisImpl (Vect)
module Board    = Board.BoardImpl
module Pose     = Pose.PoseImpl (Vect) (Basis) (Board)
module Drawer   = Drawer.DrawerImpl (Vect) (Basis) (Board) (Pose)
module Command  = Command.CommandImpl (Pose) (Drawer) (Board)
module Human    = Player_key.PlayerKey (Board)
module Computer = Player_com.PlayerCom (Board)

(*O always moves first*)
module PvC = Game.GameImpl (Board) (Drawer) (Command) (Human)    (Computer)
module CvC = Game.GameImpl (Board) (Drawer) (Command) (Computer) (Computer)
module PvP = Game.GameImpl (Board) (Drawer) (Command) (Human)    (Human)

let usage () =
    prerr_endline "usage: robot-tictactoe [pvc | cvc | pvp]";
    prerr_endline "  pvc  you (O) vs computer (X)   [default]";
    prerr_endline "  cvc  computer vs computer";
    prerr_endline "  pvp  two players on one keyboard";
    exit 1

let () =
    let game =
        match List.tl (Array.to_list Sys.argv) with
        | [] | ["pvc"] -> PvC.game
        | ["cvc"]      -> CvC.game
        | ["pvp"]      -> PvP.game
        | _            -> usage () in

    (*enable print stack trace*)
    Printexc.record_backtrace true;

    (*camera basis*)
    let b_camera = gb_basis |> Basis.rotz (-210.) |> Basis.rotx (-60.) in

    (*the robot starts at rest*)
    let ipose = Pose.rest in

    (*empty 3x3 board + mark supplies for O (cell 9) and X (cell 10)*)
    let iboard = Board.([ mark_n; mark_n; mark_n;
                          mark_n; mark_n; mark_n;
                          mark_n; mark_n; mark_n;
                          mark_o; mark_x ]) in

    Drawer.open_graph ();

    (*play games until the player quits. Each game ends on a game over screen
      that keeps the board in view: r starts a new game, q quits.*)
    let rec session () =
        let (winner, result) =
            match game b_camera (ipose, iboard) with
            | Some w when w = Board.mark_o -> (w, "O wins!")
            | Some w when w = Board.mark_x -> (w, "X wins!")
            | Some w                       -> (w, "Draw")
            | None                         -> (Board.mark_n, "Game over") in
        print_endline result;
        Drawer.set_result winner (result ^ "  \xb7  r: restart  \xb7  q: quit");
        let rec choose () =
            match Drawer.wait_key () with
            | 'r' -> true
            | 'q' -> false
            | _   -> choose () in
        if choose () then session () in

    (*closing the window ends the program, whatever it was doing. Graphics
      cannot be used after that, so this is the only place that catches it.*)
    try session () with Graphics.Graphic_failure _ -> ()
