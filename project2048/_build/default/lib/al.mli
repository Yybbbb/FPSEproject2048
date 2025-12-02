(** AI solver for 2048 using expectimax search. *)

type move = Left | Right | Up | Down

val best_move :
  ?max_depth:int ->
  ?time_budget:float ->
  Board.t ->
  move option
(** [best_move ?max_depth ?time_budget board] returns the best move the AI
    can find from [board] using expectimax with a heuristic evaluation.
    - [max_depth]: maximum search depth (default: 3).
    - [time_budget]: max seconds allowed for this search (default: 0.05).
    Returns [None] if there are no legal moves. *)
