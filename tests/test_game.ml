(*-------------------------------------
  Unit Test for Game
-------------------------------------*)
open Globals

module TestGame = struct
    module Board = Board.BoardImpl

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

    module MockCommand: Icommand.ICommand = struct
        let mark basis (pose, board) mrk i =
            Board.chg_mark board i mrk |> fun b ->
                Board.print_board b;
                (pose, b)
    end

    module Player = Player_com.PlayerCom (Board)

    module Game = Game.GameImpl (Board: Iboard.IBoard) (MockDrawer) (MockCommand) (Player) (Player)

    (*unit test*)
    let test () =
        let open Board in
        let board = [   mark_n; mark_n; mark_n;
                        mark_n; mark_n; mark_n;
                        mark_n; mark_n; mark_n;
                        mark_o (*9*); mark_x (*10*)] in
        let ipose = (0., 0., 0., 0., mark_n) in
        Printf.printf("----------------------------------------\n");
        Printf.printf("test game...\n");
        (ipose, board)
            |> Game.game gb_basis
            |> fun w -> assert(w = Some Board.mark_o);
        Printf.printf("test game done\n")
end

(*a taken cell is rejected with a message, and the player is asked again*)
module TestTaken = struct
    module Board = Board.BoardImpl

    let messages = ref []
    module LogDrawer: Idrawer.IDrawer = struct
        let open_graph () = ()
        let close_graph () = ()
        let delay sec = ()
        let draw b_camera pose board = ()
        let set_players o x = ()
        let set_status m msg = messages := msg :: !messages
        let set_result m msg = ()
        let wait_key () = 'q'
    end

    (*both players read their cells from one script, in turn order*)
    let script = ref []
    module Script: Iplayer.IPlayer = struct
        let human = true
        let play mrk board =
            match !script with
            | c :: rest -> script := rest; c
            | []        -> Stop
    end

    (*a drawer whose second frame finds Esc pressed*)
    let frames = ref 0
    module StopDrawer: Idrawer.IDrawer = struct
        include LogDrawer
        let delay sec = incr frames; if !frames = 2 then raise Stop_pressed
    end

    module StopGame = Game.GameImpl (Board) (StopDrawer) (TestGame.MockCommand) (Script) (Script)
    module Game     = Game.GameImpl (Board) (LogDrawer)  (TestGame.MockCommand) (Script) (Script)

    let test () =
        let open Board in
        let board = [   mark_n; mark_n; mark_n;
                        mark_n; mark_n; mark_n;
                        mark_n; mark_n; mark_n;
                        mark_o (*9*); mark_x (*10*)] in
        Printf.printf("----------------------------------------\n");
        Printf.printf("test taken cell...\n");
        let start = ((0., 0., 0., 0., mark_n), board) in
        let taken () = List.filter (fun m -> m = "Cell 1 is taken  \xb7  pick another") !messages
                       |> List.length in

        (*O 1, X tries 1 (taken) then 4, O 2, X 5, O 3: O wins the top row*)
        script := [Cell 0; Cell 0; Cell 3; Cell 1; Cell 4; Cell 2];
        assert (Game.game gb_basis start = Some mark_o);
        assert (!script = [] && taken () = 1);
        Printf.printf("test taken cell done\n");

        (*a player ends the game on its turn*)
        Printf.printf("test end game...\n");
        script := [Cell 0; Stop; Cell 3];
        assert (Game.game gb_basis start = None);
        assert (!script = [Cell 3]);

        (*Esc pressed while the robot is moving: the game ends before round 2*)
        script := [Cell 0; Cell 3; Cell 1; Cell 4; Cell 2];
        assert (StopGame.game gb_basis start = None);
        assert (!script = [Cell 1; Cell 4; Cell 2]);

        (*a new game starts from the empty board again*)
        script := [Cell 0; Cell 3; Cell 1; Cell 4; Cell 2];
        messages := [];
        assert (Game.game gb_basis start = Some mark_o);
        assert (!script = [] && taken () = 0);
        Printf.printf("test end game done\n")
end

let _ = TestGame.test ()
let _ = TestTaken.test ()
