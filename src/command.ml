(*-------------------------------------
  Robot commands
-------------------------------------*)
open Globals
open Ipose
open Iboard
open Idrawer
open Icommand

module CommandImpl (Pose: Ipose.IPose) (Drawer: Idrawer.IDrawer) (Board: Iboard.IBoard): Icommand.ICommand = struct
    let frame   = 0.035 (*seconds per animation frame*)
    let hover_h = 0.16  (*how high a mark is carried over the board*)
    let open_f  = 18.   (*finger angle of open jaws*)

    (*ease in and out: 0 at 0, 1 at 1, slow at both ends*)
    let ease t = t *. t *. (3. -. 2. *. t)

    (*draw pose_at t for t going from 0 to 1 in n frames; the last pose*)
    let animate b_camera board n pose_at =
        let rec step k =
            let pose = pose_at (ease (float k /. float n)) in
            Drawer.draw b_camera pose board;
            Drawer.delay frame;
            if k < n then step (k + 1) else pose in
        step 1

    (*pose over cell i with a held mark's bottom h above the plate*)
    let over i h f m =
        let (x, y, _) = Pose.mark_pos i in
        Pose.find_pose (x, y, h) f m

    (*turn all joints together toward target, taking longer for larger turns*)
    let travel b_camera target (pose, board) =
        let joints = ["base"; "arm1"; "arm2"; "finger"] in
        let delta j = Pose.get_pose target j -. Pose.get_pose pose j in
        let most = List.fold_left (fun acc j -> max acc (abs (delta j))) 0. joints in
        let n = max 10 (truncate (most /. 2.5)) in
        let at t = List.fold_left (fun p j -> Pose.chg_pose p j (t *. delta j)) pose joints in
        (animate b_camera board n at, board)

    (*move the gripper straight up or down over cell i, from height h0 to h1*)
    let vertical b_camera i h0 h1 (pose, board) =
        let f = Pose.get_pose pose "finger" in
        let m = Pose.get_pose pose "mark" in
        let at t = over i (h0 +. t *. (h1 -. h0)) f m in
        (animate b_camera board 14 at, board)

    (*open or close the jaws to finger angle f*)
    let grip b_camera f (pose, board) =
        let df = f -. Pose.get_pose pose "finger" in
        (animate b_camera board 6 (fun t -> Pose.chg_pose pose "finger" (t *. df)), board)

    (*take the mark at cell i into the closed gripper*)
    let pick i (pose, board) =
        let m = Board.get_mark board i in
        let p = Pose.chg_pose pose "mark" (m -. Pose.get_pose pose "mark") in
        (p, Board.chg_mark board i Board.mark_n)

    (*leave the held mark on cell i and refill its supply (cell 9 for O, 10 for X)*)
    let drop i (pose, board) =
        let m = Pose.get_pose pose "mark" in
        let j = if m = Board.mark_o then 9 else 10 in
        let b = board
            |> fun b -> Board.chg_mark b i m
            |> fun b -> Board.chg_mark b j m in
        (Pose.chg_pose pose "mark" (Board.mark_n -. m), b)

    (*put mark mrk on cell dst: over the supply, down, grip, up, over dst,
      down, release, up, and back to rest*)
    let mark b_camera (pose, board) mrk dst =
        let src = if mrk = Board.mark_o then 9 else 10 in
        (pose, board)
        |> travel b_camera (over src hover_h open_f Board.mark_n)
        |> vertical b_camera src hover_h 0.
        |> grip b_camera 0.
        |> pick src
        |> vertical b_camera src 0. hover_h
        |> travel b_camera (over dst hover_h 0. mrk)
        |> vertical b_camera dst hover_h 0.
        |> drop dst
        |> grip b_camera open_f
        |> vertical b_camera dst 0. hover_h
        |> travel b_camera Pose.rest
end
