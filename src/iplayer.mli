(*-------------------------------------
  IPlayer
-------------------------------------*)
open Globals

module type IPlayer = sig
    (*true for a person at the keyboard, false for the computer*)
    val human: bool

    (*the decision for mark on board. The game checks a chosen cell and asks
      again if it is taken.*)
    val play: mark -> board -> choice
end
