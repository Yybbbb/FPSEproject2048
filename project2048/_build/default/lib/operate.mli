type t = Board.t

val undo : t -> t

val delete : t -> int -> t

val swap : t -> int -> int -> t
