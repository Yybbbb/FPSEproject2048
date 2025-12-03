open Core

type t = Board.t
let set_cell = Board.set_cell
let side_len = 4
let grid_size = side_len * side_len

let tile_value (grid: int list list) (row: int) (col : int) : int = 
  let row = List.nth_exn grid row in
  List.nth_exn row col

let undo (t : t) : t =
  { t with grid = t.prev_grid; score = t.prev_score; prev_grid = t.grid; prev_score = t.score }

let delete (st : t) (pos : int) : t =
  let grid = st.grid in
  if pos < 1 || pos > grid_size then
    invalid_arg "delete: position number must be between 1 and 16";
  let row_idx = (pos - 1) / side_len in
  let col_idx = (pos - 1) mod side_len in
  let value = tile_value grid row_idx col_idx in
  if Int.equal value 0 then invalid_arg "delete: tile is already empty";
  let new_grid = set_cell grid row_idx col_idx 0 in
  { st with grid = new_grid; prev_grid = grid; prev_score = st.score }


let swap (st : t) (pos1 : int) (pos2 : int) : t =
  let grid = st.grid in
  if pos1<1 || pos1>grid_size || pos2<1 || pos2>grid_size then
    invalid_arg "swap: position number must be between 1 and 16";
  let row1, col1 = ((pos1 - 1) / side_len, (pos1 - 1) mod side_len) in
  let row2, col2 = ((pos2 - 1) / side_len, (pos2 - 1) mod side_len) in
  let v1 = tile_value grid row1 col1 in
  let v2 = tile_value grid row2 col2 in
  if v1 = 0 || v2 = 0 then invalid_arg "swap: tile value can not be 0";
  let new_grid0 = set_cell grid row1 col1 v2 in
  let new_grid = set_cell new_grid0 row2 col2 v1 in
  { st with grid = new_grid; prev_grid = grid; prev_score = st.score }
