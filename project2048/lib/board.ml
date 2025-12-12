open Core

(* 4x4 board; 0 = empty *)
type t = {
  grid  : int list list;
  score : int;               (* NEW: running total score *)
  prev_grid : int list list;
  prev_score : int;
  best_score : int;
  undo_remaining : int;
  delete_remaining : int;
  swap_remaining : int;
}

(* single RNG state for the whole module *)
let rng : Random.State.t = Random.State.make_self_init ()

let max_special_uses = 3

let empty_grid () =
  List.init 4 ~f:(fun _ -> List.init 4 ~f:(fun _ -> 0))

let empty_cells (grid : int list list) =
  let rec loop_rows r rows acc =
    match rows with
    | [] -> List.rev acc
    | row :: rest ->
        let rec loop_cols c cells acc_col =
          match cells with
          | [] -> acc_col
          | v :: vs ->
              let acc_col' = if v = 0 then (r, c) :: acc_col else acc_col in
              loop_cols (c + 1) vs acc_col'
        in
        let acc' = loop_cols 0 row acc in
        loop_rows (r + 1) rest acc'
  in
  loop_rows 0 grid []

(* 90% → 2, 10% → 4 *)
let spawn_value () =
  if Float.(Random.State.float rng 1.0 < 0.9) then 2 else 4

let set_cell (grid : int list list) (row_idx : int) (col_idx : int) (value : int) =
  List.mapi grid ~f:(fun r row ->
    if Int.equal r row_idx then
      List.mapi row ~f:(fun c cell -> if Int.equal c col_idx then value else cell)
    else
      row)

let add_random_tile (state : t) : t =
  match empty_cells state.grid with
  | [] -> state
  | cells ->
      let idx = Random.State.int rng (List.length cells) in
      let r, c = List.nth_exn cells idx in
      let g = set_cell state.grid r c (spawn_value ()) in
      { state with grid = g }

let new_game () : t =
  (* start from empty, then add two tiles; score starts at 0 *)
  let base =
    { grid = empty_grid ()
    ; score = 0
    ; prev_grid = empty_grid ()
    ; prev_score = 0
    ; best_score = 0
    ; undo_remaining = max_special_uses
    ; delete_remaining = max_special_uses
    ; swap_remaining = max_special_uses
    }
  in
  let t0 = base in
  t0 |> add_random_tile |> add_random_tile

let restart (state : t) : t = 
  let base =
    { grid = empty_grid ()
    ; score = 0
    ; prev_grid = empty_grid ()
    ; prev_score = 0
    ; best_score = state.best_score
    ; undo_remaining = max_special_uses
    ; delete_remaining = max_special_uses
    ; swap_remaining = max_special_uses
    }
  in
  let t1 = base in
  t1 |> add_random_tile |> add_random_tile

let grid  t = t.grid
let score t = t.score
let best_score t = t.best_score
let undo_remaining t = t.undo_remaining
let delete_remaining t = t.delete_remaining
let swap_remaining t = t.swap_remaining

(* movement and adjustment of grid for moving *)

type direction = Left | Right | Up | Down

let rec transpose (matrix : 'a list list) : 'a list list =
  match matrix with
  | [] -> []
  | row :: _ when List.is_empty row -> []
  | _ ->
      let heads = List.map matrix ~f:List.hd_exn in
      let tails = List.map matrix ~f:List.tl_exn in
      heads :: transpose tails

let rev_grid (matrix : int list list) : int list list =
  List.map matrix ~f:List.rev

let rotate_cw_grid (matrix : int list list) : int list list =
  matrix |> List.rev |> transpose

let rotate_ccw_grid (matrix : int list list) : int list list =
  matrix |> transpose |> List.rev

let adjust (dir : direction) (grid: int list list) : int list list =
  match dir with
  | Left -> grid
  | Right -> rev_grid grid
  | Up -> rotate_ccw_grid grid
  | Down -> rotate_cw_grid grid

let unadjust (dir : direction) (grid: int list list) : int list list =
  match dir with
  | Left -> grid
  | Right -> rev_grid grid
  | Up -> rotate_cw_grid grid
  | Down -> rotate_ccw_grid grid

let move_to_left ~(len : int) (row : int list) : int list =
  let non_zero = List.filter row ~f:(fun x -> not (Int.equal x 0)) in
  let zeros = List.init (len - List.length non_zero) ~f:(fun _ -> 0) in
  non_zero @ zeros

(* MERGE that also returns points gained on this row *)
let merge_left (row : int list) : int list * int =
  let rec aux acc gained = function
    | [] -> List.rev acc, gained
    | [x] -> List.rev (x :: acc), gained
    | x :: y :: rest ->
        if x <> 0 && Int.equal x y then
          let merged = x * 2 in
          aux (merged :: acc) (gained + merged) rest
        else
          aux (x :: acc) gained (y :: rest)
  in
  aux [] 0 row

(* Apply left movement to each row, summing points across rows. *)
let movement_left (grid: int list list) : int list list * int =
  let total_gained = ref 0 in
  let new_grid =
    List.map grid ~f:(fun row ->
      let len = List.length row in
      let after_compress = move_to_left ~len row in
      let after_merge, gained = merge_left after_compress in
      total_gained := !total_gained + gained;
      move_to_left ~len after_merge)
  in
  new_grid, !total_gained

(* assert two row is equal *)
let same_row (row1 : int list) (row2 : int list) : bool =
  List.equal (Int.equal) row1 row2 

(* check if two boards are identical (same grid and same score) *)
let unchanged (old_state : t) (new_state : t) : bool =
  let same_grid =
    List.equal same_row old_state.grid new_state.grid
  in
  same_grid && Int.equal old_state.score new_state.score

let is_initial_state (state : t) : bool =
  List.equal same_row state.prev_grid (empty_grid ())

let zero_before_nonzero (row : int list) : bool = 
  let rec aux seen_zero = function
    | [] -> false
    | x :: xs ->
      if Int.equal x 0 then aux true xs
      else if seen_zero then true
      else aux seen_zero xs
  in
  aux false row

let rec adjacent_equal (row : int list) : bool =
  match row with
  | x :: y :: rest ->
    if Int.equal x y && (not (Int.equal x 0))
      then true
    else
      adjacent_equal (y :: rest)
  | _ -> false  


let can_move_row_left(row : int list) : bool =
  zero_before_nonzero row || adjacent_equal row

let can_move (dir: direction) (grid: int list list) : bool = 
  let adjusted = adjust dir grid in
  List.exists adjusted ~f:can_move_row_left

let move_dir (dir : direction) (state:t) : t =
  let old_grid = state.grid in
  if not (can_move dir old_grid) then state
  else
    let adjusted = adjust dir old_grid in
    let moved_adjusted, gained = movement_left adjusted in
    let new_m = unadjust dir moved_adjusted in
    let new_score = state.score + gained in
  
    (* Construct the state as if the move happened *)
    let moved_state =
      { state with
        grid = new_m;
        score = new_score;
        prev_grid = old_grid;
        prev_score = state.score;
        best_score = Int.max state.best_score new_score
      }
    in
    (* If the move did nothing, return original 't'.
      If it changed something, spawn a random tile on 'moved_state'. *)
      add_random_tile moved_state

let end_game (state : t) : bool =
  let grid = state.grid in
  not (can_move Left grid 
    || can_move Right grid 
    || can_move Up grid
    || can_move Down grid)

let move_left  t = move_dir Left t
let move_right t = move_dir Right t
let move_up    t = move_dir Up t
let move_down  t = move_dir Down t
