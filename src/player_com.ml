(*-------------------------------------
  Player_Computer
-------------------------------------*)
open Globals

module PlayerCom (Board: Iboard.IBoard): Iplayer.IPlayer = struct
    let human = false

    (*play by the computer:
        1) win immediately if possible
        2) otherwise block the opponent's winning move
        3) otherwise take the first empty cell*)
    let play mrk board =
        let other m =
            if m = Board.mark_o then Board.mark_x else Board.mark_o in

        (*first empty cell where placing m wins the game, or 9 if none*)
        let rec iter m i =
            if i < 9 then
                if Board.get_mark board i <> Board.mark_n then iter m (i+1)
                else
                    if Board.winner (Board.chg_mark board i m) <> Board.mark_n then i
                    else iter m (i+1)
            else 9 in

        let i =
            iter mrk 0 |> fun i -> (*this player*)
                if i <> 9 then i
                else
            iter (other mrk) 0 |> fun i -> (*other player*)
                if i <> 9 then i
                else
            Board.empty_pos board in
        if i = 9 then Stop (*no empty cell*) else Cell i
end