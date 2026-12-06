(*-------------------------------------
   Robot pose
-------------------------------------*)
open Globals

module type IPose = sig
    (*position of cell i on the floor: 0-8 the board, 9 and 10 the O and X supplies*)
    val mark_pos: int -> vector

    (*angle of a joint ("base", "arm1", "arm2", "finger") or the held mark ("mark")*)
    val get_pose: pose -> string -> float

    (*the pose with one joint (or the held mark) changed by delta*)
    val chg_pose: pose -> string -> float -> pose

    (*the pose the robot starts in and returns to after each move: the arm
      raised clear of the board*)
    val rest: pose

    (*inverse kinematics: find_pose (x, y, h) f m is the pose, with finger f and
      held mark m, that puts the gripper straight down over the floor point (x, y)
      with the bottom of a held mark h above the top of a plate there.
      h = 0 holds the mark exactly where a mark on that cell sits.*)
    val find_pose: vector -> float -> mark -> pose
end
