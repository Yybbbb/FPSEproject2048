(** test/test_project2048.ml
    Basic property-style tests for the Expectimax AI solver (module [Al]).

    We test:
    - The AI returns some move (not [None]) on simple non-terminal boards.
    - The move chosen by the AI actually changes the board state.
*)

open Al  (* for [move] and [best_move] *)

(* ------------------------------------------------------------------------- *)
(* Helper: construct a [Board.t] from a custom grid.

   Since [Board.t] is abstract, we cannot build it directly in tests.
   Instead, we define a record with the same shape as the implementation
   in [board.ml] and use [Obj.magic] to cast it to [Board.t].

   This is acceptable in tests because:
   - We never mutate the constructed value.
   - We keep the structure in sync with the implementation.
*)
(* Suppress "unused field" warnings on this internal test-only type. *)
type raw_board = {
  grid       : int list list;
  score      : int;
  prev_grid  : int list list;
  prev_score : int;
} [@@warning "-69"]

let board_of_grid (g : int list list) : Board.t =
  let rb : raw_board = {
    grid = g;
    score = 0;
    prev_grid = g;
    prev_score = 0;
  } in
  (Obj.magic rb : Board.t)

(* Run the AI on a given grid with a configurable search depth. *)
let run_ai ?(depth = 3) (g : int list list) : move option =
  let b = board_of_grid g in
  best_move ~max_depth:depth b

(* Apply a move to a board using the [Board] movement functions. *)
let apply_move (m : move) (b : Board.t) : Board.t =
  match m with
  | Left  -> Board.move_left  b
  | Right -> Board.move_right b
  | Up    -> Board.move_up    b
  | Down  -> Board.move_down  b

(* Structural equality on 4x4 int grids. *)
let grids_equal (g1 : int list list) (g2 : int list list) : bool =
  g1 = g2

(* ------------------------------------------------------------------------- *)
(* Tests *)
(* ------------------------------------------------------------------------- *)

(* Test 1: On an almost empty grid (a single tile), the AI
   should return some move, and that move should change the board. *)
let test_best_move_on_almost_empty () =
  let g =
    [ [2; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ]
  in
  let b = board_of_grid g in
  match run_ai g with
  | None ->
      failwith "AI returned None on a board with obvious valid moves."
  | Some m ->
      let b' = apply_move m b in
      let g' = Board.grid b' in
      if grids_equal g g' then
        failwith "AI chose a move that did not change the board."
      else
        print_endline "✓ test_best_move_on_almost_empty: PASS"

(* Test 2: On a mergeable board (e.g. [2;2;0;0]), AI should still
   return a move that changes the board state. We do not require
   a specific direction (Left/Right/Up/Down), only that:
   - the move is not [None]
   - applying the move changes the grid. *)
let test_ai_changes_board_on_mergeable () =
  let g =
    [ [2; 2; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ]
  in
  let b = board_of_grid g in
  match run_ai ~depth:1 g with
  | None ->
      failwith "AI returned None on a mergeable board."
  | Some m ->
      let b' = apply_move m b in
      let g' = Board.grid b' in
      if grids_equal g g' then
        failwith "AI chose a move that did not change the board on a mergeable position."
      else
        Printf.printf "✓ test_ai_changes_board_on_mergeable: PASS (AI chose %s)\n"
          (match m with
           | Left  -> "Left"
           | Right -> "Right"
           | Up    -> "Up"
           | Down  -> "Down")

(* Test 3: On a simple non-terminal board, the AI must not return [None],
   and applying the chosen move must change the board. *)
let test_ai_returns_valid_move () =
  let g =
    [ [0; 0; 0; 2];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ]
  in
  let b = board_of_grid g in
  match run_ai ~depth:1 g with
  | None ->
      failwith "AI returned None when valid moves clearly exist."
  | Some m ->
      let b' = apply_move m b in
      let g' = Board.grid b' in
      if grids_equal g g' then
        failwith "AI chose a move that did not change the board on a simple position."
      else
        print_endline "✓ test_ai_returns_valid_move: PASS"

(* ------------------------------------------------------------------------- *)
(* Entry point: run all tests *)
(* ------------------------------------------------------------------------- *)

let () =
  test_best_move_on_almost_empty ();
  test_ai_changes_board_on_mergeable ();
  test_ai_returns_valid_move ();
  print_endline "🎉 All AI tests completed successfully."
