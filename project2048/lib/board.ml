open Core

(* 4x4 board; 0 = empty *)
type t = { grid : int array array }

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
      { grid = g }

let new_game () : t =
  (* start from empty, then add two tiles *)
  let t0 = { grid = empty_grid () } in
  t0 |> add_random_tile |> add_random_tile

(* --- movement stubs so the UI compiles --- *)
let grid t = t.grid
let move_left  t = t
let move_right t = t
let move_up    t = t
let move_down  t = t
