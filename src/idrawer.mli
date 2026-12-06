(*-------------------------------------
  IDrawer
-------------------------------------*)
open Globals

module type IDrawer = sig
    (*open a graphics window*)
    val open_graph: unit -> unit

    (*close the graphics window*)
    val close_graph: unit -> unit

    (*wait until the next animation frame is due; raises Stop_pressed if Esc was
      pressed since the previous frame (other keys pressed meanwhile are dropped)*)
    val delay: float -> unit

    (*draw robot and board*)
    val draw: basis -> pose -> board -> unit

    (*status panel: labels of the O and X players*)
    val set_players: string -> string -> unit

    (*status panel: whose turn it is (mark_n for nobody) and a message*)
    val set_status: mark -> string -> unit

    (*status panel at the end of the game: the winner (mark_n for none) and a message*)
    val set_result: mark -> string -> unit

    (*block until a key is pressed, and return it*)
    val wait_key: unit -> char
end
