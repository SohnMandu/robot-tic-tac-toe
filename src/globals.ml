(*-------------------------------------
  Global variables and helper functions
-------------------------------------*)

(* types ------------------------------
*)
type vector = float * float * float
type basis = vector * vector * vector * vector
type pose = float * float * float * float * float
type mark = float
type board = mark list
type config = pose * board

(*a player's decision on its turn*)
type choice =
    | Cell of int   (*put the mark on cell 0-8*)
    | Stop          (*end the game now*)

(*raised between animation frames when the player ends the game (Esc)*)
exception Stop_pressed

(* global variables -------------------
*)
(*vectors*)
let gv_o = (0.,0.,0.)
let gv_x = (1.,0.,0.)
let gv_y = (0.,1.,0.)
let gv_z = (0.,0.,1.)

(*basis*)
let gb_basis = (gv_o, gv_x, gv_y, gv_z)

(*robot and board geometry, shared by the kinematics and the drawer*)
let shoulder_h = 0.1  (*height of the shoulder pin above the floor*)
let arm1_len   = 0.5  (*shoulder pin to elbow pin*)
let arm2_len   = 0.5  (*elbow pin to wrist pin*)
let grip_len   = 0.13 (*wrist pin to the bottom of a held mark (the gripper points down)*)
let plate_h    = 0.05 (*thickness of a board plate*)
let mark_size  = 0.05 (*edge of a mark cube*)

(* helper functions -------------------
*)
let pi = acos (- 1.) (*3.141592*)
let pi2 = pi /. 2.
let rad2deg a = a *. 180. /. pi
let deg2rad a = a /. 180. *. pi

let abs x = if x < 0. then -. x else x
let equ x y = abs (x -. y) < 1e-10
