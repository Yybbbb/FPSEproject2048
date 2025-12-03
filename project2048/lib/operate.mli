(* type msg =
  | New_game
  | Undo
  | Hint               

type model = {
  board : Board.t;
  best  : int;
  rng   : Random.State.t;
}

val init   : ?seed:int -> unit -> model
val update : msg -> model -> model *)

type t = Board.t

val undo : t -> t

val delete : t -> int -> t

val swap : t -> int -> int -> t
