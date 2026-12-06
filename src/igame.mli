(*-------------------------------------
  IGame
-------------------------------------*)
open Globals

module type IGame = sig
    (*run a game from config: Some winner (mark_n for a draw) when it is
      played out, or None if a player ended it early*)
    val game: basis -> config -> mark option
end

