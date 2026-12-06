(*-------------------------------------
  Player_Keyboard
-------------------------------------*)
open Globals

module PlayerKey (Board: Iboard.IBoard): Iplayer.IPlayer = struct
    let human = true

    (*read a keyboard input*)
    let rec get_key () =
        let event = Graphics.wait_next_event [Graphics.Key_pressed] in
        if event.Graphics.keypressed then event.Graphics.key
        else get_key ()

    (*forget keys pressed before the turn began, e.g. while the robot was moving*)
    let flush_keys () =
        while Graphics.key_pressed () do ignore (Graphics.read_key ()) done

    (*play by human: the first of these keys pressed in this turn:
      1-9 a cell, Esc end the game*)
    let play mrk board =
        flush_keys ();
        let rec read () =
            match get_key () with
            | '1' .. '9' as k -> Cell (Char.code k - Char.code '1')
            | '\027'          -> Stop
            | _               -> read () in
        read ()
end