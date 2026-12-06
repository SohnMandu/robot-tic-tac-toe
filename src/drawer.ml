(*-------------------------------------
  Drawer: shaded rendering of the robot and board, plus the status panel
-------------------------------------*)
open Globals
open Ivector
open Ibasis
open Iboard
open Ipose
open Idrawer

module DrawerImpl (Vect: Ivector.IVect) (Basis: Ibasis.IBasis) (Board: Iboard.IBoard) (Pose: Ipose.IPose): Idrawer.IDrawer = struct

    (*fonts (FontConfig names); ignored if the graphics backend has no Xft*)
    let font_bold   = "Sans-17:bold"
    let font_text   = "Sans-15"
    let font_number = "Sans-13:bold"

    (*switching fonts is slow (a FontConfig lookup), so skip it when the font is already set.
      A missing font is ignored, but a lost window is not (see main).*)
    let current_font = ref ""
    let set_font name =
        if name <> !current_font then begin
            current_font := name;
            try Graphics.set_font name
            with Graphics.Graphic_failure msg when msg <> "fatal I/O error" -> ()
        end

    (*end of the previous delay, for frame pacing*)
    let last_tick = ref 0.

    (*open a graphics window*)
    let open_graph () =
        Graphics.open_graph " 800x800";
        Graphics.set_window_title "Robot Tic-Tac-Toe";
        Graphics.auto_synchronize false;
        last_tick := Unix.gettimeofday ()

    (*close the graphics window*)
    let close_graph () =
        Graphics.close_graph ()

    (*drop the keys pressed since the previous frame, stopping at an Esc*)
    let check_stop () =
        let rec drain () =
            if Graphics.key_pressed () then
                if Graphics.read_key () = '\027' then raise Stop_pressed else drain () in
        drain ()

    (*wait until sec has passed since the previous delay, so the time spent
      drawing a frame does not slow the animation down*)
    let delay sec =
        check_stop ();
        let wait = sec -. (Unix.gettimeofday () -. !last_tick) in
        if wait > 0. then Thread.delay wait;
        last_tick := Unix.gettimeofday ()

    (* colors ---------------------------
    *)
    let to_color (r, g, b) = Graphics.rgb r g b

    (*scale an rgb color by k*)
    let shade (r, g, b) k =
        let f c = max 0 (min 255 (truncate (float c *. k))) in
        Graphics.rgb (f r) (f g) (f b)

    let mark_rgb m =
        if      m = Board.mark_o then (225, 70, 70)
        else if m = Board.mark_x then (60, 110, 225)
        else                          (60, 65, 75)

    let mark_clr m = to_color (mark_rgb m)
    let letter m = if m = Board.mark_o then "O" else "X"

    let plinth_rgb  = (55, 61, 74)
    let base_rgb    = (90, 100, 118)
    let arm_rgb     = (178, 188, 204)
    let joint_rgb   = (120, 128, 142)
    let gripper_rgb = (72, 78, 90)
    let pad_rgb     = (240, 168, 60)
    let plate_rgb i =
        if      i = 9  then (244, 214, 214) (*O supply*)
        else if i = 10 then (214, 224, 244) (*X supply*)
        else                (228, 231, 236)

    (* 3D -> screen -----------------------
    *)
    (*global coordinates to screen; z adds a simple perspective*)
    let scr_coord (x, y, z) =
        let s = 600. in
        let p = (2. +. z) /. 3. in
        ( truncate (Float.round (s *. x *. p)) + 520,
          truncate (Float.round (s *. y *. p)) + 330 )

    let cross (a1, a2, a3) (b1, b2, b3) =
        (a2 *. b3 -. a3 *. b2, a3 *. b1 -. a1 *. b3, a1 *. b2 -. a2 *. b1)

    (*direction toward the light, in global coordinates*)
    let light = let v = (-0.4, 0.6, 1.0) in Vect.smul (1. /. Vect.len v) v

    (*twice the signed area of a screen polygon; > 0 if counterclockwise*)
    let signed_area pts =
        let n = Array.length pts in
        let a = ref 0 in
        for i = 0 to n - 1 do
            let (x1, y1) = pts.(i) and (x2, y2) = pts.((i + 1) mod n) in
            a := !a + x1 * y2 - x2 * y1
        done;
        !a

    (* frame queue ------------------------
       boxes and labels are queued while the scene is walked, then drawn
       back to front by their center depth (painter's algorithm). Sorting
       whole boxes rather than single faces keeps parts that touch face to
       face in the right order, and a box's own front faces never overlap.
    *)
    type face = (int * int) array * Graphics.color * Graphics.color (*points, fill, edge*)
    type item =
        | Box   of float * face list               (*depth, visible faces*)
        | Label of float * (int * int) * string    (*depth, center, text*)

    let queue = ref []
    let depth = function Box (z, _) | Label (z, _, _) -> z

    let flush_queue () =
        let open Graphics in
        let items = List.stable_sort (fun a b -> compare (depth a) (depth b)) !queue in
        queue := [];
        List.iter (function
            | Box (_, faces) ->
                List.iter (fun (pts, fill, edge) ->
                    set_color fill; fill_poly pts;
                    set_color edge; draw_poly pts) faces
            | Label (_, (x, y), txt) ->
                set_font font_number;
                let (w, h) = text_size txt in
                set_color (to_color (130, 136, 148));
                moveto (x - w / 2) (y - h / 2);
                draw_string txt) items

    (*queue a convex solid: corners in basis coordinates and faces as corner indices,
      counterclockwise seen from outside. It is sorted by the depth of its center
      unless depth is given.*)
    let draw_solid ?depth corners faces color =
        fun basis ->
            let g = Array.map (fun p -> Basis.v2g_basis p basis) corners in
            let s = Array.map scr_coord g in
            let visible = List.filter_map (fun f ->
                let pts = Array.map (fun i -> s.(i)) f in
                (*skip faces turned away from the camera*)
                if signed_area pts <= 0 then None
                else begin
                    let n = cross (Vect.sub g.(f.(1)) g.(f.(0))) (Vect.sub g.(f.(2)) g.(f.(0))) in
                    let n = Vect.smul (1. /. Vect.len n) n in
                    let c = shade color (0.62 +. 0.38 *. max 0. (Vect.prod n light)) in
                    (*outline in the fill color: it only closes pixel gaps between faces*)
                    Some (pts, c, c)
                end) faces in
            let z = match depth with
                | Some z -> z
                | None   -> Array.fold_left (fun acc (_, _, z) -> acc +. z) 0. g
                            /. float (Array.length g) in
            queue := Box (z, visible) :: !queue

    (*a block tapering from w0 x d0 at the bottom to w1 x d1 at the top, standing on
      the xy plane of basis*)
    let draw_frustum ?depth ?(bottom = true) ?(top = true) w0 d0 w1 d1 h color =
        let corners = [| (-.w0 /.2., -.d0 /.2., 0.); (w0 /.2., -.d0 /.2., 0.);
                         (  w0 /.2.,   d0 /.2., 0.); (-.w0 /.2., d0 /.2., 0.);
                         (-.w1 /.2., -.d1 /.2., h );  (w1 /.2., -.d1 /.2., h );
                         (  w1 /.2.,   d1 /.2., h );  (-.w1 /.2., d1 /.2., h ) |] in
        (*an end left open is covered by a rounded part*)
        let ends  = (if bottom then [ [|0; 3; 2; 1|] ] else [])
                  @ (if top    then [ [|4; 5; 6; 7|] ] else []) in
        let faces = ends @ [ [|0; 1; 5; 4|]; [|2; 3; 7; 6|];   (*front, back*)
                             [|1; 2; 6; 5|]; [|3; 0; 4; 7|] ] in (*right, left*)
        draw_solid ?depth corners faces color

    let draw_box ?depth ?bottom ?top w d h color =
        draw_frustum ?depth ?bottom ?top w d w d h color

    (*a 16-sided prism (a cylinder, to the eye) of radius r along z, from z0 to z1*)
    let draw_cylinder ?depth r z0 z1 color =
        let n = 16 in
        let ring z = Array.init n (fun i ->
            let a = 2. *. pi *. float i /. float n in (r *. cos a, r *. sin a, z)) in
        let corners = Array.append (ring z0) (ring z1) in
        let bottom  = Array.init n (fun i -> n - 1 - i) in
        let top     = Array.init n (fun i -> n + i) in
        let sides   = List.init n (fun i -> let j = (i + 1) mod n in [| i; j; n + j; n + i |]) in
        draw_solid ?depth corners (bottom :: top :: sides) color

    (*cylinder along the y axis of basis, from y0 to y1, centered at height z*)
    let draw_ycyl ?depth r y0 y1 z color basis =
        draw_cylinder ?depth r y0 y1 color
            (gb_basis |> Basis.rotx (-90.) |> Basis.translate (0., 0., z)
                      |> fun b -> Basis.b2g_basis b basis)

    let depth_of basis p = let (_, _, z) = Basis.v2g_basis p basis in z

    (*a joint part on both sides (+y and -y) of the members it holds. Center depth
      cannot order parts that only touch a long member near its end, so the part on
      the camera side is drawn right after near_d and the other one right before
      far_d; layer counts outward from the member (1 = touching it).*)
    let side_depth basis near_d far_d layer side =
        let toward = depth_of basis (0., 1., 0.) -. depth_of basis gv_o in
        if side *. toward > 0. then near_d +. 1e-3 *. float layer
        else                        far_d  -. 1e-3 *. float layer

    let draw_joint_part basis near_d far_d layer r y0 y1 z color =
        List.iter (fun side ->
            let (a, b) = if side > 0. then (y0, y1) else (-. y1, -. y0) in
            draw_ycyl ~depth:(side_depth basis near_d far_d layer side) r a b z color basis)
            [1.; -1.]

    (* status panel -----------------------
    *)
    let players   = ref ("Player", "Computer") (*labels of O and X*)
    let highlight = ref Board.mark_n            (*player marked in the panel*)
    let finished  = ref false                   (*star instead of dot once the game is over*)
    let message   = ref ""

    let fill_star cx cy r =
        let pt k =
            let a = pi2 +. float k *. pi /. 5. in
            let rr = if k mod 2 = 0 then r else r *. 0.45 in
            (cx + truncate (rr *. cos a), cy + truncate (rr *. sin a)) in
        Graphics.fill_poly (Array.init 10 pt)

    (*panel geometry: left, bottom, width, height*)
    let panel_box () =
        let (w, h) = (384, 112) in
        (16, Graphics.size_y () - 16 - h, w, h)

    let draw_panel () =
        let open Graphics in
        let (x0, y0, w, h) = panel_box () in
        let top = y0 + h in
        set_color white; fill_rect x0 y0 w h;
        set_color (to_color (205, 210, 218)); draw_rect x0 y0 w h;

        (*one row per player; the highlighted one gets a tinted band and a dot (or star)*)
        let row i m label =
            let cy = top - 21 - i * 30 in
            if !highlight = m then begin
                set_color (if m = Board.mark_o then to_color (253, 236, 236) else to_color (234, 240, 253));
                fill_rect (x0 + 1) (cy - 14) (w - 2) 28
            end;
            set_color (mark_clr m);
            if !highlight = m then
                (if !finished then fill_star (x0 + 22) cy 10. else fill_circle (x0 + 22) cy 7)
            else draw_circle (x0 + 22) cy 7;
            set_font font_bold;
            let (_, th) = text_size (letter m) in
            moveto (x0 + 42) (cy - th / 2 - 2); draw_string (letter m);
            set_font font_text;
            set_color (to_color (70, 76, 88));
            let (_, th) = text_size label in
            moveto (x0 + 70) (cy - th / 2 - 2); draw_string label in
        row 0 Board.mark_o (fst !players);
        row 1 Board.mark_x (snd !players);

        (*separator and message line*)
        let sy = top - 70 in
        set_color (to_color (228, 231, 236));
        moveto (x0 + 12) sy; lineto (x0 + w - 12) sy;
        set_font font_text;
        set_color (to_color (40, 45, 56));
        let (_, th) = text_size !message in
        moveto (x0 + 16) (y0 + (sy - y0 - th) / 2);
        draw_string !message

    (*the panel only changes on set_*, so it is rendered once and then
      copied into every animation frame as an image*)
    let panel_image = ref None

    let refresh_panel () =
        let (x0, y0, w, h) = panel_box () in
        draw_panel ();
        panel_image := Some (Graphics.get_image x0 y0 (w + 1) (h + 1));
        Graphics.synchronize ()

    let blit_panel () =
        match !panel_image with
        | Some img -> let (x0, y0, _, _) = panel_box () in Graphics.draw_image img x0 y0
        | None     -> draw_panel ()

    let set_players o x =
        players := (o, x);
        refresh_panel ()

    let set_status m msg =
        highlight := m; finished := false; message := msg;
        refresh_panel ()

    let set_result m msg =
        highlight := m; finished := true; message := msg;
        refresh_panel ()

    let wait_key () =
        (Graphics.wait_next_event [Graphics.Key_pressed]).Graphics.key

    (* scene ------------------------------
    *)
    (*draw board*)
    let draw_board board =
        let draw_mark  m = draw_box mark_size mark_size mark_size (mark_rgb m) in
        let draw_plate i = draw_box 0.18 0.18 plate_h (plate_rgb i) in
        let v_tmk        = (0.0, 0.0, plate_h) in (*top of a plate*)
        fun basis ->
            (*draw mark i and plate i in basis coord*)
            let rec iter i =
                let b_mk    =  gb_basis     (*b_mk: basis for mark i*)
                            |> Basis.translate (Pose.mark_pos i)
                            |> Basis.translate v_tmk
                            |> fun b -> Basis.b2g_basis b basis in
                let b_pl    =  gb_basis     (*b_pl: basis for plate i*)
                            |> Basis.translate (Pose.mark_pos i)
                            |> fun b -> Basis.b2g_basis b basis in
                let m = Board.get_mark board i in (*m: mark i*)

                (*a mark if there is one; otherwise the cell number (cells 1-9 only)*)
                if m <> Board.mark_n then draw_mark m b_mk
                else if i < 9 then begin
                    let (_, _, z) as c = Basis.v2g_basis v_tmk b_pl in
                    queue := Label (z +. 1e-4, scr_coord c, string_of_int (i + 1)) :: !queue
                end;

                draw_plate i b_pl;

                if i < 10 then iter (i+1) else () in
            iter 0

    (*parallel-jaw gripper, drawn in b_grip: a frame at the wrist knuckle with z
      pointing away from the wrist (straight down) and y across the jaws.
        collar     z 0.000 - 0.020
        palm       z 0.020 - 0.045
        jaws       z 0.045 - 0.093, hinged at the palm, opened by the finger angle;
                   the last 0.018 of each jaw is a rubber pad
        held mark  z 0.045 - 0.095, gripped between the jaws*)
    let knuckle = grip_len -. 0.045 -. mark_size (*wrist pin to the gripper frame*)

    let draw_gripper pose =
        let f = Pose.get_pose pose "finger" in
        let m = Pose.get_pose pose "mark" in
        fun b_grip ->
            let frame b = Basis.b2g_basis b b_grip in

            (*collar and palm*)
            draw_cylinder 0.032 0. 0.02 joint_rgb b_grip;
            draw_box 0.075 0.13 0.025 gripper_rgb (gb_basis |> Basis.translate (0., 0., 0.02) |> frame);

            (*one jaw on each side (side = -1 or 1); closed, its inner face touches the mark*)
            let jaw side ang =
                let b_jaw = gb_basis
                            |> Basis.rotx ang
                            |> Basis.translate (0., side *. 0.034, 0.045)
                            |> frame in
                let b_pad = gb_basis
                            |> Basis.translate (0., 0., 0.03)
                            |> fun b -> Basis.b2g_basis b b_jaw in
                draw_box 0.04 0.016 0.03 gripper_rgb b_jaw;
                draw_box 0.04 0.016 0.018 pad_rgb b_pad in
            jaw (-1.) f;
            jaw 1. (-. f);

            (*mark held between the jaws*)
            if m <> Board.mark_n then
                draw_box mark_size mark_size mark_size (mark_rgb m)
                    (gb_basis |> Basis.translate (0., 0., 0.045) |> frame)

    (*d2: the depth arm2 is sorted at, chosen by draw_arm1*)
    let draw_arm2 pose d2 =
        let b  = Pose.get_pose pose "base" in
        let a1 = Pose.get_pose pose "arm1" in
        let a2 = Pose.get_pose pose "arm2" in
        fun b_a2 ->
            (*wrist: its pitch cancels the tilt of the arms so the gripper points
              straight down, and its roll cancels the turn of the base so the
              gripper stays square to the board*)
            let b_tip  = gb_basis
                        |> Basis.translate (0., 0., arm2_len)
                        |> fun b -> Basis.b2g_basis b b_a2 in
            let b_grip = gb_basis
                        |> Basis.translate (0., 0., knuckle)
                        |> Basis.rotz (b -. 90.)
                        |> Basis.roty (180. -. a1 -. a2)
                        |> fun g -> Basis.b2g_basis g b_tip in
            draw_gripper pose b_grip;

            (*arm2, tapering toward the wrist, with a rounded root at the elbow*)
            draw_frustum ~depth:d2 ~bottom:false 0.1 0.1 0.08 0.08 arm2_len arm_rgb b_a2;
            draw_ycyl ~depth:(d2 -. 1e-5) 0.05 (-0.05) 0.05 0. arm_rgb b_a2;

            (*wrist knuckle over the end of arm2, and its pin caps*)
            let d = max d2 (depth_of b_tip gv_o) in
            draw_ycyl ~depth:(d +. 1e-4) 0.036 (-0.046) 0.046 0. joint_rgb b_tip;
            draw_joint_part b_tip d (d -. 1.) 1 0.016 0.046 0.051 0. pad_rgb

    (*the arms are one solid bar each with rounded ends, pinned together at the
      elbow; arm2 is drawn over arm1 on the side facing the camera*)
    let draw_arm1 pose =
        fun b_a1 ->
            let b_a2    = gb_basis  (*b_a2: basis for arm 2, at the elbow pin*)
                        |> Basis.roty (Pose.get_pose pose "arm2")
                        |> Basis.translate (0., 0., arm1_len)
                        |> fun b -> Basis.b2g_basis b b_a1 in
            let d1 = depth_of b_a1 (0., 0., arm1_len /. 2.) in (*center of arm1*)
            let toward = depth_of b_a1 (0., 1., 0.) -. depth_of b_a1 gv_o in
            let d2 = depth_of b_a2 (0., 0., arm2_len /. 2.) in  (*center of arm2*)
            let d2 = if toward > 0. then max d2 (d1 +. 2e-3) else min d2 (d1 -. 2e-3) in
            let (near_d, far_d) = (max d1 d2, min d1 d2) in

            (*draw arm2 in b_a2 basis*)
            draw_arm2 pose d2 b_a2;

            (*arm1, tapering toward the elbow, rounded at both ends*)
            draw_frustum ~depth:d1 ~bottom:false ~top:false 0.12 0.12 0.1 0.1 arm1_len arm_rgb b_a1;
            draw_ycyl ~depth:(d1 -. 1e-5) 0.06 (-0.06) 0.06 0. arm_rgb b_a1;
            draw_ycyl ~depth:(d1 -. 1e-5) 0.05 (-0.05) 0.05 arm1_len arm_rgb b_a1;

            (*elbow: a hub and the pin cap on each side*)
            draw_joint_part b_a1 near_d far_d 1 0.036 0.05  0.056 arm1_len joint_rgb;
            draw_joint_part b_a1 near_d far_d 2 0.02  0.056 0.066 arm1_len pad_rgb

    let draw_base pose =
        fun b_bs ->
            let b_a1    = gb_basis   (*b_a1: basis for arm 1, at the shoulder pin*)
                        |> Basis.roty (Pose.get_pose pose "arm1")
                        |> Basis.translate (0., 0., shoulder_h)
                        |> fun b -> Basis.b2g_basis b b_bs in

            (*draw arm1 in b_a1 basis*)
            draw_arm1 pose b_a1;

            (*turntable*)
            draw_cylinder 0.14 0.02 0.05 base_rgb b_bs;

            (*shoulder: a yoke plate, a hub, and the pin cap on each side of arm1*)
            let d = depth_of b_a1 (0., 0., arm1_len /. 2.) in (*center of arm1*)
            draw_joint_part b_bs d d 1 0.074 0.064 0.084 shoulder_h base_rgb;
            draw_joint_part b_bs d d 2 0.04  0.084 0.09  shoulder_h joint_rgb;
            draw_joint_part b_bs d d 3 0.022 0.09  0.096 shoulder_h pad_rgb

    let draw_robot pose =
        fun basis ->
            (*plinth fixed to the floor*)
            draw_cylinder 0.18 0. 0.02 plinth_rgb basis;

            let b_bs    = gb_basis  (*b_bs: basis for base*)
                        |> Basis.rotz (Pose.get_pose pose "base")
                        |> fun b -> Basis.b2g_basis b basis in
            (*draw base in b_bs basis*)
            draw_base pose b_bs

    (*soft vertical gradient behind the scene*)
    let draw_background () =
        let open Graphics in
        let (w, h) = (size_x (), size_y ()) in
        for y = 0 to h - 1 do
            let t = float y /. float h in
            let c v0 v1 = truncate (float v0 +. t *. float (v1 - v0)) in
            set_color (Graphics.rgb (c 226 250) (c 230 251) (c 237 253));
            moveto 0 y; lineto w y
        done

    (*draw robot and board*)
    let draw b_camera pose board =
        draw_background ();
        draw_robot pose  b_camera;
        draw_board board b_camera;
        flush_queue ();
        blit_panel ();
        Graphics.synchronize ()
end
