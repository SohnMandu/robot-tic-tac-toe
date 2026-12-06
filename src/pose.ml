(*-------------------------------------
   Robot pose
-------------------------------------*)
open Globals
open Ivector
open Ibasis
open Iboard
open Ipose

module PoseImpl (Vect: Ivector.IVect) (Basis: Ibasis.IBasis) (Board: Iboard.IBoard): Ipose.IPose = struct
    (*the position of the mark at index i*)
    let mark_pos = function
        | 0 -> ( 0.2, 0.8, 0.)
        | 1 -> (  0., 0.8, 0.)
        | 2 -> (-0.2, 0.8, 0.)
        | 3 -> ( 0.2, 0.6, 0.)
        | 4 -> (  0., 0.6, 0.)
        | 5 -> (-0.2, 0.6, 0.)
        | 6 -> ( 0.2, 0.4, 0.)
        | 7 -> (  0., 0.4, 0.)
        | 8 -> (-0.2, 0.4, 0.)
        | 9 -> ( 0.5, 0.4, 0.)
        | 10-> ( 0.5, 0.6, 0.)
        | _ -> assert false

    let rest = (90., -5., 105., 0., Board.mark_n)

    (*the specified angle of the pose*)
    let get_pose (b, a1, a2, f, m) =
        function sel ->
            if sel = "base" then b
            else if sel = "arm1" then a1
            else if sel = "arm2" then a2
            else if sel = "finger" then f
            else if sel = "mark" then m
            else assert false

    (*the pose whose joint is changed by delta*)
    let chg_pose (b, a1, a2, f, m) joint delta =
        if joint = "base" then (b +. delta, a1, a2, f, m)
        else if joint = "arm1" then (b, a1 +. delta, a2, f, m)
        else if joint = "arm2" then (b, a1, a2 +. delta, f, m)
        else if joint = "finger" then (b, a1, a2, f +. delta, m)
        else if joint = "mark" then (b, a1, a2, f, m +. delta)
        else assert false

    (*inverse kinematics, elbow up. The gripper always points straight down (the
      drawer turns the wrist to keep it so), so placing the mark fixes the wrist pin
      at grip_len above it, and only the two arms have to reach the wrist pin.
        b : base angle (deg) measured from the x axis
        a1: arm1 angle (deg) measured from the z axis
        a2: arm2 angle (deg) measured from arm1*)
    let find_pose (x, y, h) =
        fun f m ->
            let b  = rad2deg (atan2 y x) in
            (*wrist pin relative to the shoulder pin, in the arm's vertical plane*)
            let r  = sqrt (x *. x +. y *. y) in
            let z  = plate_h +. h +. grip_len -. shoulder_h in
            let d  = sqrt (r *. r +. z *. z) in
            (*law of cosines: angle at the shoulder between arm1 and the line to
              the wrist pin, and angle at the elbow between the arms*)
            let l1 = arm1_len and l2 = arm2_len in
            let s  = acos ((l1 *. l1 +. d *. d -. l2 *. l2) /. (2. *. l1 *. d)) in
            let e  = acos ((l1 *. l1 +. l2 *. l2 -. d *. d) /. (2. *. l1 *. l2)) in
            let a1 = 90. -. rad2deg (atan2 z r +. s) in
            let a2 = 180. -. rad2deg e in
            (b, a1, a2, f, m)
end