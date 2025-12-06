(** test/test_project2048.ml *)

open Al  (* for [move] and [best_move] *)
open Core (* Used for List checks *)

(* ------------------------------------------------------------------------- *)
(* Helper: construct a [Board.t] from a custom grid. *)

(* This type must exactly match Board.t in board.ml *)
type raw_board = {
  grid       : int list list;
  score      : int;
  prev_grid  : int list list;
  prev_score : int;
  best_score : int; 
} [@@warning "-69"]

let board_of_grid (g : int list list) : Board.t =
  let rb : raw_board = {
    grid = g;
    score = 0;
    prev_grid = g;
    prev_score = 0;
    best_score = 0;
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
  List.equal (List.equal Int.equal) g1 g2

(* ------------------------------------------------------------------------- *)
(* AI Tests *)
(* ------------------------------------------------------------------------- *)

let test_best_move_on_almost_empty () =
  let g =
    [ [2; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ]
  in
  let b = board_of_grid g in
  match run_ai g with
  | None -> failwith "AI returned None on a board with obvious valid moves."
  | Some m ->
      let b' = apply_move m b in
      let g' = Board.grid b' in
      if grids_equal g g' then
        failwith "AI chose a move that did not change the board."
      else
        print_endline "✓ test_best_move_on_almost_empty: PASS"

let test_ai_changes_board_on_mergeable () =
  let g =
    [ [2; 2; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ]
  in
  let b = board_of_grid g in
  match run_ai ~depth:1 g with
  | None -> failwith "AI returned None on a mergeable board."
  | Some m ->
      let b' = apply_move m b in
      let g' = Board.grid b' in
      if grids_equal g g' then
        failwith "AI chose a move that did not change the board on a mergeable position."
      else
        Printf.printf "✓ test_ai_changes_board_on_mergeable: PASS (AI chose %s)\n"
          (match m with Left -> "Left" | Right -> "Right" | Up -> "Up" | Down -> "Down")

let test_ai_returns_valid_move () =
  let g =
    [ [0; 0; 0; 2];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ]
  in
  let b = board_of_grid g in
  match run_ai ~depth:1 g with
  | None -> failwith "AI returned None when valid moves clearly exist."
  | Some m ->
      let b' = apply_move m b in
      let g' = Board.grid b' in
      if grids_equal g g' then
        failwith "AI chose a move that did not change the board on a simple position."
      else
        print_endline "✓ test_ai_returns_valid_move: PASS"

(* ------------------------------------------------------------------------- *)
(* Board Logic Tests *)
(* ------------------------------------------------------------------------- *)

let test_board_merge_logic () =
  let g =
    [ [2; 2; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ]
  in
  let b = board_of_grid g in
  let b' = Board.move_left b in
  let g' = Board.grid b' in
  let row0 = List.hd_exn g' in
  
  (* The first cell should be 4 (2+2) *)
  if List.hd_exn row0 <> 4 then
    failwith "test_board_merge_logic: Tiles failed to merge. Expected 4 at (0,0)."
  else
    (* Score check: 2+2 = 4 points gained *)
    if Board.score b' <> 4 then
      failwith "test_board_merge_logic: Score calculation incorrect."
    else
      print_endline "✓ test_board_merge_logic: PASS"

let test_game_over_true () =
  let g =
    [ [2; 4; 2; 4];
      [4; 2; 4; 2];
      [2; 4; 2; 4];
      [4; 2; 4; 2] ]
  in
  let b = board_of_grid g in
  if not (Board.end_game b) then
    failwith "test_game_over_true: Failed to detect game over state."
  else
    print_endline "✓ test_game_over_true: PASS"

let test_game_over_false () =
  let g =
    [ [2; 2; 2; 4]; (* Merge possible at (0,0)-(0,1) *)
      [4; 2; 4; 2];
      [2; 4; 2; 4];
      [4; 2; 4; 2] ]
  in
  let b = board_of_grid g in
  if Board.end_game b then
    failwith "test_game_over_false: Incorrectly flagged game over when merge was possible."
  else
    print_endline "✓ test_game_over_false: PASS"

let test_move_up () =
  let g = 
    [ [2; 0; 0; 0];
      [2; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ]
  in
  let b = board_of_grid g in
  let b' = Board.move_up b in
  let g' = Board.grid b' in
  
  (* Check (0,0) is 4 *)
  let cell_0_0 = List.nth_exn (List.nth_exn g' 0) 0 in
  if cell_0_0 <> 4 then
    failwith (Printf.sprintf "test_move_up: Expected 4 at (0,0), got %d" cell_0_0)
  else
    print_endline "✓ test_move_up: PASS"

let test_spawn_condition () = 
  let g = 
    [ [2; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ]
  in
  let b = board_of_grid g in
  
  (* Move Left: No change -> No spawn *)
  let b_left = Board.move_left b in
  let count_left = List.sum (module Int) (List.concat (Board.grid b_left)) ~f:(fun x -> if x > 0 then 1 else 0) in
  if count_left <> 1 then 
    failwith "test_spawn_condition: Tile spawned on invalid move (Left)."
  else
    
  (* Move Right: Change -> Spawn *)
  let b_right = Board.move_right b in
  let count_right = List.sum (module Int) (List.concat (Board.grid b_right)) ~f:(fun x -> if x > 0 then 1 else 0) in
  if count_right <> 2 then
    failwith "test_spawn_condition: Tile failed to spawn on valid move (Right)."
  else
    print_endline "✓ test_spawn_condition: PASS"


(* ------------------------------------------------------------------------- *)
(* Operate Logic Tests (NEW) *)
(* ------------------------------------------------------------------------- *)

let test_operate_undo () =
  let g = 
    [ [2; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ] 
  in
  let b = board_of_grid g in
  (* Move right changes the board to [0;0;0;2] and records prev_grid *)
  let b_moved = Board.move_right b in
  
  if grids_equal (Board.grid b_moved) g then
    failwith "test_operate_undo: Setup failed, move didn't change board";

  let b_undo = Operate.undo b_moved in
  if not (grids_equal (Board.grid b_undo) g) then
    failwith "test_operate_undo: Undo failed to restore grid"
  else
    print_endline "✓ test_operate_undo: PASS"

let test_operate_delete () =
  let g = 
    [ [2; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ] 
  in
  let b = board_of_grid g in
  (* Position 1 corresponds to (0,0) which is 2 *)
  let b_del = Operate.delete b 1 in
  let cell_0_0 = List.nth_exn (List.nth_exn (Board.grid b_del) 0) 0 in
  
  if cell_0_0 <> 0 then
    failwith "test_operate_delete: Failed to delete tile at pos 1";
    
  (* Verify undo works after delete *)
  let b_restored = Operate.undo b_del in
  if not (grids_equal (Board.grid b_restored) g) then
    failwith "test_operate_delete: Undo failed to restore grid after delete"
  else begin
    (* Test Exception: Deleting an empty tile *)
    try
      ignore (Operate.delete b 2); (* Pos 2 is (0,1) which is 0 *)
      failwith "test_operate_delete: Should have raised exception for empty tile"
    with
    | Invalid_argument _ -> print_endline "✓ test_operate_delete: PASS"
    | _ -> failwith "test_operate_delete: Raised wrong exception type"
  end

let test_operate_swap () =
  let g = 
    [ [2; 4; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ] 
  in
  let b = board_of_grid g in
  (* Swap pos 1 (value 2) and pos 2 (value 4) *)
  let b_swap = Operate.swap b 1 2 in
  let g_swap = Board.grid b_swap in
  
  let v1 = List.nth_exn (List.nth_exn g_swap 0) 0 in
  let v2 = List.nth_exn (List.nth_exn g_swap 0) 1 in
  
  if v1 <> 4 || v2 <> 2 then
    failwith (Printf.sprintf "test_operate_swap: Expected 4,2 but got %d,%d" v1 v2);
    
  (* Verify undo works after swap *)
  let b_restored = Operate.undo b_swap in
  if not (grids_equal (Board.grid b_restored) g) then
    failwith "test_operate_swap: Undo failed to restore grid after swap"
  else begin
    (* Test Exception: Swapping with an empty tile *)
    try
      ignore (Operate.swap b 1 3); (* Pos 1 is 2, Pos 3 is 0 *)
      failwith "test_operate_swap: Should have raised exception for swapping with empty tile"
    with
    | Invalid_argument _ -> print_endline "✓ test_operate_swap: PASS"
    | _ -> failwith "test_operate_swap: Raised wrong exception type"
  end

(* ------------------------------------------------------------------------- *)
(* Entry point: run all tests *)
(* ------------------------------------------------------------------------- *)

let () =
  print_endline "--- AI Tests ---";
  test_best_move_on_almost_empty ();
  test_ai_changes_board_on_mergeable ();
  test_ai_returns_valid_move ();
  
  print_endline "\n--- Board Logic Tests ---";
  test_board_merge_logic ();
  test_game_over_true ();
  test_game_over_false ();
  test_move_up ();
  test_spawn_condition ();

  print_endline "\n--- Operate Logic Tests ---";
  test_operate_undo ();
  test_operate_delete ();
  test_operate_swap ();
  
  print_endline "\n🎉 All tests completed successfully."