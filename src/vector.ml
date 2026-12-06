(*-------------------------------------
  Vector 3D
-------------------------------------*)
open Globals

module VectImpl: Ivector.IVect = struct

    (*vector addition*)
    let add (x, y, z) (u, v, w) =
        (x +. u, y +. v, z +. w)
    (*vector subtraction*)
    let sub (x, y, z) (u, v, w) =
        (x -. u, y -. v, z -. w)
    (*scalar multiplication*)
    let smul s (x, y, z)  =
        (s *. x, s *. y, s *. z)
    (*inner product*)
    let prod (x, y, z) (u, v, w) =
        x *. u +. y *. v +. z *. w
    (*length of a vector*)
    let len v =
        sqrt(prod v v)
    (*vector rotation*)
    let rot2d ang (x, y) =
        let r = deg2rad ang in (*a in deg to r in radian*)
        ( (cos r) *. x -. (sin r) *. y,
          (sin r) *. x +. (cos r) *. y )

    let rotx ang (x, y, z) =
        rot2d ang (y, z) |> fun (u, v) -> (x, u, v)

    let roty ang (x, y, z) =
        rot2d ang (z, x) |> fun (u, v) -> (v, y, u)

    let rotz ang (x, y, z) =
        rot2d ang (x, y) |> fun (u, v) -> (u, v, z)
end