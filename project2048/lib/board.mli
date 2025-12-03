(** The board is a 4x4 grid of ints. 0 means empty. *)
type t = {
  grid  : int list list;
  score : int;               (* NEW: running total score *)
  prev_grid : int list list;
  prev_score : int;
  best_score : int
}

val new_game : unit -> t
(** [new_game ()] is a fresh starting board. For now this can be hardcoded. *)
val end_game : t -> bool

val restart: t -> t

(* val grid : t -> int list list *)
(** [grid b] is the 4x4 matrix for rendering expressed as a list of rows. *)
val score : t -> int
val best_score : t-> int

val move_left  : t -> t
val move_right : t -> t
val move_up    : t -> t
val move_down  : t -> t
(** Each [move_*] should eventually:
    - slide tiles
    - merge equal touching tiles once
    - fill zeros
    For now you can just return [t] as-is so the UI compiles.
*)

val set_cell : int list list -> int -> int -> int -> int list list

(* val add_random_tile : t -> t *)
(** After a successful move, spawn 2 or 4 in an empty cell.
    For now, stub this as identity.
*)



