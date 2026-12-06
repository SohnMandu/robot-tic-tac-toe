(*-------------------------------------
  Game
-------------------------------------*)
open Globals
open Iboard
open Idrawer
open Icommand
open Igame
open Iplayer

module GameImpl (Board: Iboard.IBoard) (Drawer: Idrawer.IDrawer) (Command: Icommand.ICommand) (PlayerO: Iplayer.IPlayer) (PlayerX: Iplayer.IPlayer): Igame.IGame = struct

    let letter m = if m = Board.mark_o then "O" else "X"

    (*names shown in the status panel*)
    let show_players () =
        let name human = if human then "Player" else "Computer" in
        if PlayerO.human && PlayerX.human
        then Drawer.set_players "Player 1" "Player 2"
        else Drawer.set_players (name PlayerO.human) (name PlayerX.human)

    (*show whose turn it is; cell is the chosen cell once the player has decided*)
    let show_turn mrk human cell =
        Drawer.set_status mrk
            (match cell with
             | None when human -> "Press 1-9  \xb7  Esc: end game"
             | None            -> "Thinking..."
             | Some i          -> Printf.sprintf "Placing %s on cell %d  \xb7  Esc: end" (letter mrk) (i + 1))

    (*how a game stops: played out (the winner, mark_n for a draw), or ended
      early by a player*)
    type ending = Over of mark | Stopped

    (*one move by the player of mrk: Ok config once the robot has placed the
      mark, or Error ending if the game stops here*)
    let move b_camera config mrk human play =
        let board = snd config in
        show_turn mrk human None;
        (*ask until the player picks a free cell (or ends the game)*)
        let rec choose () =
            match play mrk board with
            | Cell i when Board.get_mark board i <> Board.mark_n ->
                Drawer.set_status mrk (Printf.sprintf "Cell %d is taken  \xb7  pick another" (i + 1));
                choose ()
            | c -> c in
        match choose () with
        | Cell i ->
            show_turn mrk human (Some i);
            let (pose, board) = Command.mark b_camera config mrk i in
            if Board.game_over board then Error (Over (Board.winner board))
            else Ok (pose, board)
        | Stop -> Error Stopped

    (*one round: O moves, then X*)
    let rec round b_camera (pose, board) =
        Drawer.delay 0.05; (*to make drawer get correct window sizes*)
        Drawer.draw b_camera pose board;
        match move b_camera (pose, board) Board.mark_o PlayerO.human PlayerO.play with
        | Error ending -> ending
        | Ok config ->
        match move b_camera config Board.mark_x PlayerX.human PlayerX.play with
        | Error ending -> ending
        | Ok config    -> round b_camera config

    (*run the game; Esc ends it on a player's turn or while the robot is moving*)
    let game b_camera config =
        show_players ();
        match round b_camera config with
        | Over winner            -> Some winner
        | Stopped                -> None
        | exception Stop_pressed -> None
end
