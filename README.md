# Robot Tic-Tac-Toe

A 3D robot arm that plays tic-tac-toe. Instead of just drawing an O or an X,
the robot picks each mark up from a supply cell, swings it over the board,
and drops it in place, animating every joint along the way.

![You (O) beating the computer (X) in four moves](docs/demo.gif)

Written in OCaml, built around the module system (signatures and functors),
with all 3D rendering done by hand on top of the 2D `Graphics` library.

## Features

- **Robot arm with inverse kinematics:** a turntable base, two tapered links
  with pinned joints, and a parallel-jaw gripper. Joint angles for any target
  cell come from the law of cosines, and the wrist keeps the gripper pointing
  straight down and square to the board, like a pick-and-place robot.
- **Smooth motion:** all joints move together with ease-in/ease-out, and the
  gripper comes straight down onto a mark and straight back up, so a mark
  never jumps when it is picked up or set down.
- **Hand-rolled 3D rendering:** each link has its own coordinate frame, built
  from its parent's frame by rotating and translating. Solids are
  projected with a simple perspective model, flat-shaded against a light
  direction, back-face culled and drawn back to front (painter's algorithm).
- **Status panel:** shows whose turn it is, what the robot is doing, and the
  result. The board shows the number of every free cell.
- **Three game modes:** you vs the computer, computer vs computer, or two
  players on one keyboard.
- **Computer player:** wins if it can, blocks if it has to, and otherwise
  takes the first free cell.
- **Unit-tested core:** every component sits behind a signature, so vectors,
  frames, board, kinematics, commands, the computer player and the game loop
  are tested in isolation. Mock drawer and command modules stand in for the
  graphics, so the tests need no window.

## Requirements

- OCaml 4.14 (via [opam](https://opam.ocaml.org/))
- The `graphics` library: `opam install graphics`
- macOS only: [XQuartz](https://www.xquartz.org/) (`brew install --cask xquartz`).
  Log out and back in after installing it so `DISPLAY` is set.

## Build and run

```sh
make                # builds ./robot-tictactoe
make run            # you (O) vs computer (X)
make run MODE=cvc   # computer vs computer
make run MODE=pvp   # two players
make test           # unit tests
```

or run the binary directly: `./robot-tictactoe [pvc | cvc | pvp]`.

If `graphics` lives somewhere unusual, point the build at it:
`make GRAPHICS=/path/to/lib/graphics`.

## Controls

Click the window, then press the number shown on a free cell (**1–9**) to place
your mark. A taken cell is refused with a message, and keys pressed while the
robot is still moving are ignored. Press **Esc** at any time, even while the
robot is moving, to end the game. Every game ends on a game over screen that
keeps the board in view: press **r** to play again or **q** to quit. Closing
the window quits at any time.

## Project layout

```
src/
  globals.ml               shared types (vector, basis, pose, board) and math helpers
  ivector.mli  vector.ml   3D vector operations and rotations
  ibasis.mli   basis.ml    coordinate frames: scale / translate / rotate / compose
  iboard.mli   board.ml    board state, winner detection
  ipose.mli    pose.ml     robot pose (joint angles + held mark), inverse kinematics
  idrawer.mli  drawer.ml   shaded rendering of the robot and board, status panel
  icommand.mli command.ml  animated move / pick / drop sequences
  iplayer.mli  player_com.ml  player_key.ml   computer and keyboard players
  igame.mli    game.ml     turn loop, parameterised over two players
  main.ml                  wires the functors together and selects a game mode
tests/
  test_*.ml                unit tests for each module
```

## How it works

A **pose** is `(base, arm1, arm2, finger, held_mark)`. The wrist is not part
of it: its pitch is always `180 - arm1 - arm2` (pointing down) and its roll
cancels the base turn. So `Pose.find_pose` only has to bring the wrist pin to a
point above the target, which is a two-link problem solved with the law of
cosines. To place a mark, the robot:

1. swings over the supply cell, turning all joints at once,
2. comes straight down (the wrist height is interpolated and the pose is
   solved again for every frame) and closes the jaws on the mark,
3. lifts straight up and swings over the target cell,
4. comes straight down, opens the jaws, lifts again, and returns to its rest
   pose, clear of the board.

At the bottom of each descent the held mark sits exactly where a mark on the
board would, so handing it between the gripper and the board is seamless. The
robot and board share their dimensions through `Globals`, and a unit test
walks the arm's frames forward from the solved angles to check that the wrist
lands where it should for every cell.

Each frame, `Drawer` walks the arm from the base outward. Every link's frame is
its parent's frame times its own local transform, so moving a parent joint
automatically carries every child link with it.

Every part is a convex solid (a box, a tapered block, or a 16-sided prism for
round parts). For each one, only the faces turned toward the camera are kept,
and each is shaded by the angle it makes with the light. The solids are then
sorted by depth and painted back to front. Joint parts sit beside long links,
where center depth is misleading, so each is placed directly in front of or
behind the link depending on which side of it faces the camera. The status
panel only changes between moves, so it is rendered once and pasted into each
animation frame as an image.

Because `Game.GameImpl` is a functor over two `IPlayer` modules, a game mode is
just a different pair of players:

```ocaml
module PvC = Game.GameImpl (Board) (Drawer) (Command) (Human)    (Computer)
module CvC = Game.GameImpl (Board) (Drawer) (Command) (Computer) (Computer)
```
