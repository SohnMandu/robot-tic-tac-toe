(*-------------------------------------
   Unit Test for Robot pose
-------------------------------------*)
open Globals

module TestPose = struct
    module Vect  = Vector.VectImpl
    module Basis = Basis.BasisImpl (Vect)
    module Board = Board.BoardImpl
    module Pose  = Pose.PoseImpl (Vect) (Basis) (Board)

    (*unit equ_pose*)
    let equ_pose () =
        let open Board in
        let pose = (90., 30., 60., 0., mark_n) in
        let equ_pose pose (b, a1, a2, f, m) =
            assert (equ b  (Pose.get_pose pose "base"));
            assert (equ a1 (Pose.get_pose pose "arm1"));
            assert (equ a2 (Pose.get_pose pose "arm2"));
            assert (equ f  (Pose.get_pose pose "finger"));
            assert (equ m  (Pose.get_pose pose "mark")) in

        Printf.printf("----------------------------------------\n");
        Printf.printf("test pose...\n");
        equ_pose pose (90., 30., 60., 0., mark_n);

        equ_pose (Pose.chg_pose pose "base" 5.)     (95., 30., 60., 0., mark_n);
        equ_pose (Pose.chg_pose pose "arm1" 5.)     (90., 35., 60., 0., mark_n);
        equ_pose (Pose.chg_pose pose "arm2" 5.)     (90., 30., 65., 0., mark_n);
        equ_pose (Pose.chg_pose pose "finger" 5.)   (90., 30., 60., 5., mark_n);
        equ_pose (Pose.chg_pose pose "mark" mark_o) (90., 30., 60., 0., mark_o);

        (*find_pose: walking the arm's frames forward from the found angles (as
          the drawer does) must land the wrist pin grip_len above where the
          held mark's bottom should be, for every cell and a few heights*)
        let wrist_pin pose =
            let get = Pose.get_pose pose in
            let b_bs = gb_basis |> Basis.rotz (get "base") in
            let b_a1 = Basis.b2g_basis (gb_basis |> Basis.roty (get "arm1")
                                                 |> Basis.translate (0., 0., shoulder_h)) b_bs in
            let b_a2 = Basis.b2g_basis (gb_basis |> Basis.roty (get "arm2")
                                                 |> Basis.translate (0., 0., arm1_len)) b_a1 in
            Basis.v2g_basis (0., 0., arm2_len) b_a2 in
        let near (x1, y1, z1) (x2, y2, z2) =
            abs (x1 -. x2) < 1e-9 && abs (y1 -. y2) < 1e-9 && abs (z1 -. z2) < 1e-9 in
        List.iter (fun i ->
            let (x, y, _) = Pose.mark_pos i in
            List.iter (fun h ->
                let p = Pose.find_pose (x, y, h) 3. mark_o in
                assert (near (wrist_pin p) (x, y, plate_h +. h +. grip_len));
                assert (equ 3.     (Pose.get_pose p "finger"));
                assert (equ mark_o (Pose.get_pose p "mark"))) [0.; 0.08; 0.16])
            (List.init 11 (fun i -> i));
        Printf.printf("test pose done\n")
end

let _ = TestPose.equ_pose ()
