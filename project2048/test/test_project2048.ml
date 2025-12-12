(** test/test_project2048.ml *)

open Al  (* for [move] and [best_move] *)
open Core (* Used for List checks *)

(* ------------------------------------------------------------------------- *)
(* Helper: construct a [Board.t] from a custom grid. *)

(* This type must exactly match Board.t in board.ml *)
type raw_board = {
  grid  : int list list;
  score : int;               (* NEW: running total score *)
  prev_grid : int list list;
  prev_score : int;
  best_score : int;
  undo_remaining : int;
  delete_remaining : int;
  swap_remaining : int;
} [@@warning "-69"]

let board_of_grid (g : int list list) : Board.t =
  let rb : raw_board = {
    grid = g;
    score = 0;
    prev_grid = g;
    prev_score = 0;
    best_score = 0;
    undo_remaining = 3;
    delete_remaining = 3;
    swap_remaining = 3;
  } in
  (Obj.magic rb : Board.t)

(* SMART CHECKER:
   Because Board.move_* functions automatically spawn a random tile (2 or 4)
   after a valid move, we cannot check for simple equality.
   
   This function verifies that the actual result is identical to the 'expected'
   grid, EXCEPT for exactly one newly spawned tile in a previously empty slot.
*)
let verify_grid_matches_except_spawn (expected : int list list) (actual : int list list) : unit =
  let flat_exp = List.concat expected in
  let flat_act = List.concat actual in
  
  (* Zips the lists and finds indices where they differ *)
  let diffs = 
    List.map2_exn flat_exp flat_act ~f:(fun e a -> (e, a))
    |> List.filter ~f:(fun (e, a) -> e <> a)
  in

  match diffs with
  | [] -> () (* Perfect match (happens if move resulted in NO change, so no spawn) *)
  | [(e, a)] -> 
      (* Exactly one difference found. 
         It is valid ONLY if the expected slot was 0 (empty) 
         and the actual slot is now 2 or 4 (spawned value). *)
      if e = 0 && (a = 2 || a = 4) then () 
      else failwith (Printf.sprintf "Invalid spawn! Expected slot to be 0 becoming 2/4, but got %d -> %d" e a)
  | _ -> 
      (* More than one difference means the move logic itself was wrong *)
      failwith (Printf.sprintf "Grid mismatch! Found %d differences (should be 0 or 1).\nExpected:\n%s\nActual:\n%s" 
        (List.length diffs)
        (Sexp.to_string_hum (List.sexp_of_t (List.sexp_of_t Int.sexp_of_t) expected))
        (Sexp.to_string_hum (List.sexp_of_t (List.sexp_of_t Int.sexp_of_t) actual)))

(* Wrapper to run a specific test case *)
let check_move (name : string) (input : int list list) (move_fn : Board.t -> Board.t) (expected : int list list) =
  let b = board_of_grid input in
  let b' = move_fn b in
  let actual = Board.grid b' in
  try
    verify_grid_matches_except_spawn expected actual;
    print_endline ("✓ " ^ name ^ ": PASS")
  with Failure msg ->
    print_endline ("✗ " ^ name ^ ": FAIL");
    print_endline ("  Error: " ^ msg)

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

(* --- LEFT MOVES --- *)

let test_left_slide () =
  (* [0 2 0 0] -> [2 0 0 0] *)
  check_move "Left: Simple Slide"
    [ [0; 2; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]
    Board.move_left
    [ [2; 0; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]

let test_left_merge () =
  (* [2 2 0 0] -> [4 0 0 0] *)
  check_move "Left: Simple Merge"
    [ [2; 2; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]
    Board.move_left
    [ [4; 0; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]

let test_left_merge_gap () =
  (* [2 0 2 0] -> [4 0 0 0] (merges across empty space) *)
  check_move "Left: Merge across gap"
    [ [2; 0; 2; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]
    Board.move_left
    [ [4; 0; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]

let test_left_double_merge () =
  (* [2 2 2 2] -> [4 4 0 0] (merges twice in one row) *)
  check_move "Left: Double Merge"
    [ [2; 2; 2; 2]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]
    Board.move_left
    [ [4; 4; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]

let test_left_priority () =
  (* [4 2 2 0] -> [4 4 0 0] (First 4 stays, subsequent 2s merge) *)
  check_move "Left: Priority (Right Merge)"
    [ [4; 2; 2; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]
    Board.move_left
    [ [4; 4; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]

let test_left_priority_2 () =
  (* [2 2 4 0] -> [4 4 0 0] (Leftmost 2s merge first) *)
  check_move "Left: Priority (Left Merge)"
    [ [2; 2; 4; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]
    Board.move_left
    [ [4; 4; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]


(* --- RIGHT MOVES --- *)

let test_right_slide () =
  (* [2 0 0 0] -> [0 0 0 2] *)
  check_move "Right: Simple Slide"
    [ [2; 0; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]
    Board.move_right
    [ [0; 0; 0; 2]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]

let test_right_merge () =
  (* [0 0 2 2] -> [0 0 0 4] *)
  check_move "Right: Simple Merge"
    [ [0; 0; 2; 2]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]
    Board.move_right
    [ [0; 0; 0; 4]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]

let test_right_stack () =
  (* [2 2 4 8] -> [0 4 4 8] (2s merge into 4, others slide) *)
  check_move "Right: Complex Stack"
    [ [2; 2; 4; 8]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]
    Board.move_right
    [ [0; 4; 4; 8]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]


(* --- UP MOVES --- *)

let test_up_slide () =
  (* Col 0: [0; 2; 0; 0] -> [2; 0; 0; 0] *)
  check_move "Up: Simple Slide"
    [ [0;0;0;0]; [2;0;0;0]; [0;0;0;0]; [0;0;0;0] ]
    Board.move_up
    [ [2;0;0;0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]

let test_up_merge () =
  (* Col 0: [2; 0; 2; 4] -> [4; 4; 0; 0] *)
  check_move "Up: Merge Column"
    [ [2;0;0;0]; [0;0;0;0]; [2;0;0;0]; [4;0;0;0] ]
    Board.move_up
    [ [4;0;0;0]; [4;0;0;0]; [0;0;0;0]; [0;0;0;0] ]


(* --- DOWN MOVES --- *)

let test_down_slide () =
  (* Col 0: [2; 0; 0; 0] -> [0; 0; 0; 2] *)
  check_move "Down: Simple Slide"
    [ [2;0;0;0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0] ]
    Board.move_down
    [ [0;0;0;0]; [0;0;0;0]; [0;0;0;0]; [2;0;0;0] ]

let test_down_merge () =
  (* Col 0: [2; 2; 0; 0] -> [0; 0; 0; 4] *)
  check_move "Down: Merge Column"
    [ [2;0;0;0]; [2;0;0;0]; [0;0;0;0]; [0;0;0;0] ]
    Board.move_down
    [ [0;0;0;0]; [0;0;0;0]; [0;0;0;0]; [4;0;0;0] ]
    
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
(* INITIALIZATION & RESTART TESTS *)
(* ------------------------------------------------------------------------- *)

let test_new_game_and_restart () =
  (* 1. Test NEW GAME *)
  let b_new = Board.new_game () in
  
  (* Check that grid has exactly 2 non-zero tiles (standard start) *)
  let flat_grid = List.concat (Board.grid b_new) in
  let non_zeros = List.count flat_grid ~f:(fun x -> x > 0) in
  if non_zeros <> 2 then
    failwith (Printf.sprintf "new_game: Expected 2 starting tiles, found %d" non_zeros);

  (* Check initial values *)
  if Board.score b_new <> 0 then failwith "new_game: Score should be 0";
  
  (* Check powerups manually *)
  if Board.undo_remaining b_new <> 3 then failwith "new_game: Undo should start at 3";
  if Board.delete_remaining b_new <> 3 then failwith "new_game: Delete should start at 3";
  if Board.swap_remaining b_new <> 3 then failwith "new_game: Swap should start at 3";

  (* 2. Test RESTART (Preserves Best Score) *)
  (* Create a 'played' state with a high score and used powerups *)
  let raw_played = {
    grid = [[2;2;2;2]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0]];
    score = 100;
    prev_grid = [];
    prev_score = 90;
    best_score = 5000; (* High score we want to keep *)
    undo_remaining = 0; (* Exhausted powerups *)
    delete_remaining = 0;
    swap_remaining = 0;
  } in
  let b_played = (Obj.magic raw_played : Board.t) in
  
  (* Restart the game from this played state *)
  let b_restarted = Board.restart b_played in

  (* VERIFICATIONS *)
  (* Score should reset to 0 *)
  if Board.score b_restarted <> 0 then 
    failwith "restart: Score did not reset to 0";
    
  (* Powerups should reset to 3 *)
  if Board.undo_remaining b_restarted <> 3 then failwith "restart: Undo did not reset to 3";
  if Board.delete_remaining b_restarted <> 3 then failwith "restart: Delete did not reset to 3";
  if Board.swap_remaining b_restarted <> 3 then failwith "restart: Swap did not reset to 3";
  
  (* Best Score should persist! *)
  if Board.best_score b_restarted <> 5000 then
    failwith (Printf.sprintf "restart: Failed to preserve best_score. Expected 5000, got %d" (Board.best_score b_restarted));
    
  print_endline "✓ test_new_game_and_restart: PASS"
  
(* ------------------------------------------------------------------------- *)
(* Operate Logic Tests *)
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

let test_operate_undo_initial_state () =
  let board = Board.new_game () in
  try
    ignore (Operate.undo board);
    failwith "test_operate_undo_initial_state: Expected exception was not raised"
  with
  | Invalid_argument msg ->
      if String.is_substring msg ~substring:"nothing to undo" then
        print_endline "✓ test_operate_undo_initial_state: PASS"
      else
        failwith
          (Printf.sprintf
             "test_operate_undo_initial_state: Wrong exception message: %s" msg)
  | _ ->
      failwith "test_operate_undo_initial_state: Wrong exception type raised"

let test_operate_undo_nothing () =
  (* Setup a board. board_of_grid sets prev_grid = grid, so history is identical. *)
  let g = [[2; 0; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0]] in
  let b = board_of_grid g in

  try
    ignore (Operate.undo b);
    failwith "test_operate_undo_nothing: Expected exception was not raised"
  with
  | Invalid_argument msg ->
      if String.is_substring msg ~substring:"nothing to undo" then
        print_endline "✓ test_operate_undo_nothing: PASS"
      else
        failwith (Printf.sprintf "test_operate_undo_nothing: Wrong exception message: %s" msg)
  | _ -> failwith "test_operate_undo_nothing: Wrong exception type raised"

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


let test_operate_exceptions () =
  (* Setup a standard board *)
  let g = [[2; 4; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0]] in
  let b = board_of_grid g in
  
  (* Helper to modify raw fields safely *)
  let set_raw_field b field_setter =
    let raw = (Obj.magic b : raw_board) in
    let new_raw = field_setter raw in
    (Obj.magic new_raw : Board.t)
  in

  (* 1. Test Undo: Nothing to undo *)
  begin try
    ignore (Operate.undo b);
    failwith "Expected 'undo: nothing to undo' exception"
  with
  | Invalid_argument msg when String.is_substring msg ~substring:"nothing to undo" -> ()
  | _ -> failwith "Wrong exception for undoing unchanged board"
  end;

  (* 2. Test Undo: Limit Reached *)
  let b_no_undo = set_raw_field b (fun r -> { r with undo_remaining = 0 }) in
  begin try
    ignore (Operate.undo b_no_undo);
    failwith "Expected 'undo: no uses remaining' exception"
  with
  | Invalid_argument msg when String.is_substring msg ~substring:"no uses remaining" -> ()
  | _ -> failwith "Wrong exception for undo limit"
  end;

  (* 3. Test Delete: Limit Reached *)
  let b_no_del = set_raw_field b (fun r -> { r with delete_remaining = 0 }) in
  begin try
    ignore (Operate.delete b_no_del 1);
    failwith "Expected 'delete: no uses remaining' exception"
  with
  | Invalid_argument msg when String.is_substring msg ~substring:"no uses remaining" -> ()
  | _ -> failwith "Wrong exception for delete limit"
  end;

  (* 4. Test Delete: Invalid Position *)
  begin try
    ignore (Operate.delete b 0);
    failwith "Expected exception for delete pos 0"
  with Invalid_argument _ -> ()
  end;

  (* 5. Test Delete: Already Empty *)
  begin try
    ignore (Operate.delete b 3); (* Pos 3 is (0,2) which is 0 *)
    failwith "Expected 'delete: tile is already empty' exception"
  with
  | Invalid_argument msg when String.is_substring msg ~substring:"already empty" -> ()
  | _ -> failwith "Wrong exception for deleting empty tile"
  end;

  (* 6. Test Swap: Limit Reached *)
  let b_no_swap = set_raw_field b (fun r -> { r with swap_remaining = 0 }) in
  begin try
    ignore (Operate.swap b_no_swap 1 2);
    failwith "Expected 'swap: no uses remaining' exception"
  with
  | Invalid_argument msg when String.is_substring msg ~substring:"no uses remaining" -> ()
  | _ -> failwith "Wrong exception for swap limit"
  end;

  (* 7. Test Swap: Invalid Position *)
  begin try
    ignore (Operate.swap b 1 17);
    failwith "Expected exception for swap pos 17"
  with Invalid_argument _ -> ()
  end;

  (* 8. Test Swap: Tile Value is 0 *)
  begin try
    ignore (Operate.swap b 1 3);
    failwith "Expected 'swap: tile value can not be 0' exception"
  with
  | Invalid_argument msg when String.is_substring msg ~substring:"can not be 0" -> ()
  | _ -> failwith "Wrong exception for swapping empty tile"
  end;

  print_endline "✓ test_operate_exceptions: PASS"

let test_operate_undo_multiple () =
  (* Setup: 
     State 0: [2 0 0 0] ...
     State 1: Move Right -> [0 0 0 2] (auto-spawn might happen, but we focus on prev_grid)
     State 2: Move Left  -> [2 0 0 0] (or [4 ...] if spawn merged)
     
     If we undo from State 2, we should get back to State 1.
  *)
  let g = [[2; 0; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0]] in
  let b0 = board_of_grid g in
  
  let b1 = Board.move_right b0 in
  let b2 = Board.move_left b1 in
  
  (* Undo b2 should return b1's grid *)
  let b_undo = Operate.undo b2 in
  
  if grids_equal (Board.grid b_undo) (Board.grid b1) then
    print_endline "✓ test_operate_undo_multiple: PASS"
  else
    failwith "test_operate_undo_multiple: Undo failed to step back one move correctly."

let test_operate_swap_bounds () =
  let g = [[2; 4; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0]] in
  let b = board_of_grid g in
  
  try
    ignore (Operate.swap b 1 0); (* Pos 2 is 0 -> Invalid *)
    failwith "test_operate_swap_bounds: Should have failed on invalid pos 0"
  with
  | Invalid_argument _ -> print_endline "✓ test_operate_swap_bounds: PASS"
  | _ -> failwith "test_operate_swap_bounds: Wrong exception type"

let test_operate_swap_same_pos () =
  (* Swapping a tile with itself *)
  let g = [[2; 0; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0]] in
  let b = board_of_grid g in
  
  let b_swap = Operate.swap b 1 1 in
  if grids_equal (Board.grid b_swap) g then
    print_endline "✓ test_operate_swap_same_pos: PASS"
  else
    failwith "test_operate_swap_same_pos: Swapping same position changed the board?"

let test_operate_preserves_score () =
  (* Operations shouldn't reset the score to 0 *)
  let g = [[2; 0; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0]] in
  (* Hack to set initial score to 100 *)
  let raw : raw_board =
    { grid = g
    ; score = 100
    ; prev_grid = g
    ; prev_score = 90
    ; best_score = 200
    ; undo_remaining = 3
    ; delete_remaining = 3
    ; swap_remaining = 3
    }
  in
  let b = (Obj.magic raw : Board.t) in
  
  let b_del = Operate.delete b 1 in
  if Board.score b_del <> 100 then
    failwith "test_operate_preserves_score: Delete changed the current score";
    
  let raw2 : raw_board =
    { grid = [[2; 4; 0; 0]; [0;0;0;0]; [0;0;0;0]; [0;0;0;0]]
    ; score = 50
    ; prev_grid = g
    ; prev_score = 40
    ; best_score = 100
    ; undo_remaining = 3
    ; delete_remaining = 3
    ; swap_remaining = 3
    }
  in
  let b2 = (Obj.magic raw2 : Board.t) in
  let b_swap = Operate.swap b2 1 2 in
  
  if Board.score b_swap <> 50 then
    failwith "test_operate_preserves_score: Swap changed the current score"
  else
    print_endline "✓ test_operate_preserves_score: PASS"

let test_special_usage_limits () =
  let base_grid =
    [ [2; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ]
  in
  (* Undo should decrement remaining uses and fail when exhausted. *)
  let raw_undo : raw_board =
    { grid = base_grid
    ; score = 0
    ; prev_grid = base_grid
    ; prev_score = 0
    ; best_score = 0
    ; undo_remaining = 1
    ; delete_remaining = 3
    ; swap_remaining = 3
    }
  in
  let board_undo = (Obj.magic raw_undo : Board.t) in
  let board_after_move = Board.move_right board_undo in
  let board_after_undo = Operate.undo board_after_move in
  if Board.undo_remaining board_after_undo <> 0 then
    failwith "test_special_usage_limits: Undo did not decrement remaining uses";
  let raw_no_undo = { raw_undo with undo_remaining = 0; prev_grid = base_grid; grid = Board.grid board_after_move } in
  (match Result.try_with (fun () -> Operate.undo (Obj.magic raw_no_undo : Board.t)) with
   | Error (Invalid_argument _) -> ()
   | Ok _ ->
       failwith "test_special_usage_limits: Undo should fail when no uses remain"
   | Error _ -> failwith "test_special_usage_limits: Undo raised unexpected exception");

  (* Delete should decrement remaining uses and fail when exhausted. *)
  let raw_delete : raw_board =
    { raw_undo with delete_remaining = 1; undo_remaining = 3; swap_remaining = 3 }
  in
  let board_delete = (Obj.magic raw_delete : Board.t) in
  let board_after_delete = Operate.delete board_delete 1 in
  if Board.delete_remaining board_after_delete <> 0 then
    failwith "test_special_usage_limits: Delete did not decrement remaining uses";
  let raw_no_delete = { raw_delete with delete_remaining = 0 } in
  (match Result.try_with (fun () -> Operate.delete (Obj.magic raw_no_delete : Board.t) 1) with
   | Error (Invalid_argument _) -> ()
   | Ok _ ->
       failwith "test_special_usage_limits: Delete should fail when no uses remain"
   | Error _ -> failwith "test_special_usage_limits: Delete raised unexpected exception");

  (* Swap should decrement remaining uses and fail when exhausted. *)
  let swap_grid =
    [ [2; 4; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0];
      [0; 0; 0; 0] ]
  in
  let raw_swap : raw_board =
    { grid = swap_grid
    ; score = 0
    ; prev_grid = swap_grid
    ; prev_score = 0
    ; best_score = 0
    ; undo_remaining = 3
    ; delete_remaining = 3
    ; swap_remaining = 1
    }
  in
  let board_swap = (Obj.magic raw_swap : Board.t) in
  let board_after_swap = Operate.swap board_swap 1 2 in
  if Board.swap_remaining board_after_swap <> 0 then
    failwith "test_special_usage_limits: Swap did not decrement remaining uses";
  let raw_no_swap = { raw_swap with swap_remaining = 0 } in
  (match Result.try_with (fun () -> Operate.swap (Obj.magic raw_no_swap : Board.t) 1 2) with
   | Error (Invalid_argument _) -> print_endline "✓ test_special_usage_limits: PASS"
   | Ok _ ->
       failwith "test_special_usage_limits: Swap should fail when no uses remain"
   | Error _ -> failwith "test_special_usage_limits: Swap raised unexpected exception")

(* ------------------------------------------------------------------------- *)
(* Entry point: run all tests *)
(* ------------------------------------------------------------------------- *)

let () =
  print_endline "--- AI Tests ---";
  test_best_move_on_almost_empty ();
  test_ai_changes_board_on_mergeable ();
  test_ai_returns_valid_move ();
  
  print_endline "\n--- Board Logic Tests ---";
  
  test_left_slide ();
  test_left_merge ();
  test_left_merge_gap ();
  test_left_double_merge ();
  test_left_priority ();
  test_left_priority_2 ();
  
  test_right_slide ();
  test_right_merge ();
  test_right_stack ();
  
  test_up_slide ();
  test_up_merge ();
  
  test_down_slide ();
  test_down_merge ();

  test_board_merge_logic ();
  test_game_over_true ();
  test_game_over_false ();
  test_move_up ();
  test_spawn_condition ();
  test_new_game_and_restart ();

  print_endline "\n--- Operate Logic Tests ---";
  test_operate_undo ();
  test_operate_undo_initial_state ();
  test_operate_undo_nothing ();
  test_operate_delete ();
  test_operate_swap ();
  test_operate_undo_multiple ();
  test_operate_swap_bounds ();
  test_operate_swap_same_pos ();
  test_operate_preserves_score ();
  test_special_usage_limits ();
  test_operate_exceptions ();

  print_endline "\n🎉 All tests completed successfully."
