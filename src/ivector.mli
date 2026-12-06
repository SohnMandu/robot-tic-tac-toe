(*-------------------------------------
  Vector 3D
-------------------------------------*)
open Globals

module type IVect = sig
  val add : vector -> vector -> vector
  val sub : vector -> vector -> vector
  val smul : float -> vector -> vector
  val prod : vector -> vector -> float
  val len : vector -> float
  val rotx : float -> vector -> vector
  val roty : float -> vector -> vector
  val rotz : float -> vector -> vector
end