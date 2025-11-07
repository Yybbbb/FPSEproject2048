open Core

(* 4x4 board; 0 = empty *)
type t = {
  grid  : int array array;
  score : int;               (* NEW: running total score *)
}

(* single RNG state for the whole module *)
let rng : Random.State.t = Random.State.make_self_init ()

(* helpers *)
let empty_grid () =
  Array.init 4 ~f:(fun _ -> Array.init 4 ~f:(fun _ -> 0))

let copy_grid (g : int array array) =
  Array.map g ~f:Array.copy

let empty_cells (g : int array array) =
  let cells = ref [] in
  for r = 0 to 3 do
    for c = 0 to 3 do
      if g.(r).(c) = 0 then cells := (r, c) :: !cells
    done
  done;
  !cells

(* 90% → 2, 10% → 4 *)
let spawn_value () =
  if Float.(Random.State.float rng 1.0 < 0.9) then 2 else 4

let add_random_tile (t : t) : t =
  let g = copy_grid t.grid in
  match empty_cells g with
  | [] -> t
  | cells ->
      let idx = Random.State.int rng (List.length cells) in
      let r, c = List.nth_exn cells idx in
      g.(r).(c) <- spawn_value ();
      { grid = g; score = t.score }

let new_game () : t =
  (* start from empty, then add two tiles; score starts at 0 *)
  let t0 = { grid = empty_grid (); score = 0 } in
  t0 |> add_random_tile |> add_random_tile

let grid  t = t.grid
let score t = t.score

(* movement and adjustment of grid for moving *)

type direction = Left | Right | Up | Down

let rev_grid (m : int array array) : int array array =
  let row_len = Array.length m in
  let col_len = Array.length m.(0) in
  let res = Array.init row_len ~f:(fun _ -> Array.create ~len:col_len 0) in
  for i = 0 to row_len-1 do
    for j = 0 to col_len-1 do
      res.(i).(j) <- m.(i).(col_len-1-j)
    done
  done;
  res

let rotate_cw_grid (m : int array array) : int array array =
  let row_len = Array.length m in
  let col_len = Array.length m.(0) in
  let res = Array.init row_len ~f:(fun _ -> Array.create ~len:col_len 0) in
  for i = 0 to row_len-1 do
    for j = 0 to col_len-1 do
      res.(j).(col_len-1-i) <- m.(i).(j)
    done
  done;
  res

let rotate_ccw_grid (m : int array array) : int array array =
  let row_len = Array.length m in
  let col_len = Array.length m.(0) in
  let res = Array.init row_len ~f:(fun _ -> Array.create ~len:col_len 0) in
  for i = 0 to row_len-1 do
    for j = 0 to col_len-1 do
      res.(col_len-1-j).(i) <- m.(i).(j)
    done
  done;
  res

let adjust (dir : direction) (grid: int array array) : int array array =
  match dir with
  | Left -> grid
  | Right -> rev_grid grid
  | Up -> rotate_ccw_grid grid
  | Down -> rotate_cw_grid grid

let unadjust (dir : direction) (grid: int array array) : int array array =
  match dir with
  | Left -> grid
  | Right -> rev_grid grid
  | Up -> rotate_cw_grid grid
  | Down -> rotate_ccw_grid grid

let move_to_left (g : int array) : int array =
  let len = Array.length g in
  let compress =
    Array.fold_right g ~init:[] ~f:(fun x acc -> if x <> 0 then x :: acc else acc)
  in
  let res = Array.create 0 ~len in
  let rec fill i = function
    | [] -> ()
    | x :: xs -> res.(i) <- x; fill (i + 1) xs
  in
  fill 0 compress;
  res

(* MERGE that also returns points gained on this row *)
let merge_left (g : int array) : int array * int =
  let len = Array.length g in
  let res = Array.copy g in
  let gained = ref 0 in
  let i = ref 0 in
  while !i < len - 1 do
    if res.(!i) <> 0 && res.(!i) = res.(!i + 1) then begin
      let merged = res.(!i) * 2 in
      res.(!i) <- merged;
      res.(!i + 1) <- 0;
      gained := !gained + merged;  (* 2048 scoring rule *)
      i := !i + 2
    end else
      i := !i + 1
  done;
  res, !gained

(* Apply left movement to each row, summing points across rows. *)
let movement_left (m: int array array) : int array array * int =
  let total_gained = ref 0 in
  let new_m =
    Array.map m ~f:(fun row ->
      let after_compress = move_to_left row in
      let after_merge, gained = merge_left after_compress in
      total_gained := !total_gained + gained;
      move_to_left after_merge)
  in
  new_m, !total_gained

let move_dir (dir : direction) (t:t) : t =
  let m = t.grid in
  let adjusted = adjust dir m in
  let moved_adjusted, gained = movement_left adjusted in
  let new_m = unadjust dir moved_adjusted in
  { grid = new_m; score = t.score + gained }

let move_left  t = move_dir Left t
let move_right t = move_dir Right t
let move_up    t = move_dir Up t
let move_down  t = move_dir Down t
