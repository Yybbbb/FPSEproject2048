open Core

(* 4x4 board; 0 = empty *)
type t = {
  grid  : int list list;
  score : int;               (* NEW: running total score *)
  prev_grid : int list list;
  prev_score : int;
  best_score : int
}

(* single RNG state for the whole module *)
let rng : Random.State.t = Random.State.make_self_init ()

let empty_grid () =
  List.init 4 ~f:(fun _ -> List.init 4 ~f:(fun _ -> 0))

let empty_cells (g : int list list) =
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
  loop_rows 0 g []

(* 90% → 2, 10% → 4 *)
let spawn_value () =
  if Float.(Random.State.float rng 1.0 < 0.9) then 2 else 4

let set_cell (grid : int list list) (row_idx : int) (col_idx : int) (value : int) =
  List.mapi grid ~f:(fun r row ->
    if Int.equal r row_idx then
      List.mapi row ~f:(fun c cell -> if Int.equal c col_idx then value else cell)
    else
      row)

let add_random_tile (t : t) : t =
  match empty_cells t.grid with
  | [] -> t
  | cells ->
      let idx = Random.State.int rng (List.length cells) in
      let r, c = List.nth_exn cells idx in
      let g = set_cell t.grid r c (spawn_value ()) in
      { grid = g; score = t.score; prev_grid = t.prev_grid; prev_score = t.prev_score; best_score = t.best_score }

let new_game () : t =
  (* start from empty, then add two tiles; score starts at 0 *)
  let t0 = { grid = empty_grid (); score = 0; prev_grid = empty_grid (); prev_score = 0; best_score = 0 } in
  t0 |> add_random_tile |> add_random_tile

let restart (t : t) : t = 
  let t1 = { grid = empty_grid (); score = 0; prev_grid = empty_grid (); prev_score = 0; best_score = t.best_score } in
  t1 |> add_random_tile |> add_random_tile

let grid  t = t.grid
let score t = t.score
let best_score t = t.best_score

(* movement and adjustment of grid for moving *)

type direction = Left | Right | Up | Down

let rec transpose (m : 'a list list) : 'a list list =
  match m with
  | [] -> []
  | row :: _ when List.is_empty row -> []
  | _ ->
      let heads = List.map m ~f:List.hd_exn in
      let tails = List.map m ~f:List.tl_exn in
      heads :: transpose tails

let rev_grid (m : int list list) : int list list =
  List.map m ~f:List.rev

let rotate_cw_grid (m : int list list) : int list list =
  m |> List.rev |> transpose

let rotate_ccw_grid (m : int list list) : int list list =
  m |> transpose |> List.rev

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
let movement_left (m: int list list) : int list list * int =
  let total_gained = ref 0 in
  let new_m =
    List.map m ~f:(fun row ->
      let len = List.length row in
      let after_compress = move_to_left ~len row in
      let after_merge, gained = merge_left after_compress in
      total_gained := !total_gained + gained;
      move_to_left ~len after_merge)
  in
  new_m, !total_gained

(* assert two row is equal *)
let same_row (row1 : int list) (row2 : int list) : bool =
  List.equal (Int.equal) row1 row2 

(* check if two boards are identical (same grid and same score) *)
let unchanged (old_t : t) (t : t) : bool =
  let same_grid =
    List.equal same_row old_t.grid t.grid
  in
  same_grid && Int.equal old_t.score t.score

let move_dir (dir : direction) (t:t) : t =
  let m = t.grid in
  let adjusted = adjust dir m in
  let moved_adjusted, gained = movement_left adjusted in
  let new_m = unadjust dir moved_adjusted in
  let new_score = t.score + gained in
  
  (* Construct the state as if the move happened *)
  let moved_state = { 
    grid = new_m; 
    score = new_score; 
    prev_grid = m; 
    prev_score = t.score;
    best_score = Int.max t.best_score new_score
  } in

  (* If the move did nothing, return original 't'.
     If it changed something, spawn a random tile on 'moved_state'. *)
  if unchanged t moved_state then 
    t 
  else 
    add_random_tile moved_state

let end_game (t : t) : bool =
  let t_left  = move_dir Left  t in
  let t_right = move_dir Right t in
  let t_up    = move_dir Up    t in
  let t_down  = move_dir Down  t in
  unchanged t t_left
  && unchanged t t_right
  && unchanged t t_up
  && unchanged t t_down

let move_left  t = move_dir Left t
let move_right t = move_dir Right t
let move_up    t = move_dir Up t
let move_down  t = move_dir Down t
