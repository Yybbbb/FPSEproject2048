open Board

type move = Left | Right | Up | Down

let all_moves = [ Left; Right; Up; Down ]

let apply_move (b : t) (m : move) : t =
  match m with
  | Left  -> move_left b
  | Right -> move_right b
  | Up    -> move_up b
  | Down  -> move_down b

(* Compare boards by their visible grid. *)
let grids_equal (b1 : t) (b2 : t) : bool =
  grid b1 = grid b2

let legal_moves (b : t) : move list =
  List.filter
    (fun m ->
       let b' = apply_move b m in
       not (grids_equal b b'))
    all_moves

let is_terminal (b : t) : bool =
  legal_moves b = []

(* ---------- Heuristic evaluation ---------- *)

(* Convert grid: int list list -> int array array for easier indexing. *)
let matrix_of_grid (g : int list list) : int array array =
  Array.of_list (List.map Array.of_list g)

let float_of_int = float_of_int

(* 1) Empty cells: more empty cells is good. *)
let empty_cells_score (m : int array array) : float =
  let empties = ref 0 in
  Array.iter
    (fun row ->
       Array.iter
         (fun v -> if v = 0 then incr empties)
         row)
    m;
  1000. *. float_of_int !empties

(* 2) Smoothness: penalize large differences between neighbors. *)
let smoothness (m : int array array) : float =
  let penalty = ref 0. in
  let h = Array.length m in
  let w = Array.length m.(0) in
  for i = 0 to h - 1 do
    for j = 0 to w - 1 do
      let v = m.(i).(j) in
      if v <> 0 then begin
        if i + 1 < h then
          let u = m.(i+1).(j) in
          if u <> 0 then
            penalty := !penalty +. abs_float (float_of_int (v - u));
        if j + 1 < w then
          let u = m.(i).(j+1) in
          if u <> 0 then
            penalty := !penalty +. abs_float (float_of_int (v - u));
      end
    done
  done;
  -. !penalty

(* 3) Monotonicity: prefer rows/cols that are consistently increasing or decreasing. *)
let monotonicity (m : int array array) : float =
  let h = Array.length m in
  let w = Array.length m.(0) in
  let row_score = ref 0. in
  let col_score = ref 0. in

  (* Rows *)
  for i = 0 to h - 1 do
    let inc = ref 0 in
    let dec = ref 0 in
    for j = 0 to w - 2 do
      let a = m.(i).(j) in
      let b = m.(i).(j+1) in
      if a <= b then incr inc else incr dec
    done;
    row_score := !row_score +. float_of_int (max !inc !dec)
  done;

  (* Columns *)
  for j = 0 to w - 1 do
    let inc = ref 0 in
    let dec = ref 0 in
    for i = 0 to h - 2 do
      let a = m.(i).(j) in
      let b = m.(i+1).(j) in
      if a <= b then incr inc else incr dec
    done;
    col_score := !col_score +. float_of_int (max !inc !dec)
  done;

  10. *. (!row_score +. !col_score)

(* 4) Corner max bonus: encourage the largest tile to sit in a corner. *)
let corner_max_bonus (m : int array array) : float =
  let h = Array.length m in
  let w = Array.length m.(0) in
  let maxv = ref 0 in
  Array.iter
    (fun row -> Array.iter (fun v -> if v > !maxv then maxv := v) row)
    m;
  let corners = [ m.(0).(0); m.(0).(w-1); m.(h-1).(0); m.(h-1).(w-1) ] in
  if List.exists (fun v -> v = !maxv) corners then 20000. else 0.

(* Combine everything + actual score as a base. *)
let eval (b : t) : float =
  let m = matrix_of_grid (grid b) in
  let s_score = float_of_int (score b) in
  s_score
  +. empty_cells_score m
  +. smoothness m
  +. monotonicity m
  +. corner_max_bonus m

(* ---------- Expectimax search with sampling + time budget ---------- *)

let now () = Unix.gettimeofday ()

type turn = Max | Chance

(* How many samples to approximate the chance node (random spawn). *)
let chance_samples = 4

let rec value ~deadline ~depth ~turn (b : t) : float =
  (* Stop if depth exhausted, board terminal, or time is up. *)
  if depth = 0 || is_terminal b || now () > deadline then
    eval b
  else
    match turn with
    | Max -> max_value ~deadline ~depth b
    | Chance -> chance_value ~deadline ~depth b

and max_value ~deadline ~depth (b : t) : float =
  let moves = legal_moves b in
  match moves with
  | [] -> eval b
  | _ ->
    List.fold_left
      (fun acc m ->
         if now () > deadline then acc
         else
           let b' = apply_move b m in
           (* After a player move, it becomes a chance node. *)
           let v = value ~deadline ~depth:(depth - 1) ~turn:Chance b' in
           if v > acc then v else acc)
      neg_infinity
      moves

and chance_value ~deadline ~depth (b : t) : float =
  (* Approximate expected value by sampling add_random_tile several times. *)
  if chance_samples <= 0 then eval b
  else
    let rec loop k acc =
      if k = 0 then acc /. float_of_int chance_samples
      else
        let b' = add_random_tile b in
        let v = value ~deadline ~depth:(depth - 1) ~turn:Max b' in
        loop (k - 1) (acc +. v)
    in
    loop chance_samples 0.

let best_move ?(max_depth = 3) ?(time_budget = 0.05) (b : t) : move option =
  let moves = legal_moves b in
  match moves with
  | [] -> None
  | m0 :: _ ->
    let deadline = now () +. time_budget in
    let best_m = ref m0 in
    let best_v = ref neg_infinity in
    List.iter
      (fun m ->
         if now () <= deadline then begin
           let b' = apply_move b m in
           let v = value ~deadline ~depth:(max_depth - 1) ~turn:Chance b' in
           if v > !best_v then begin
             best_v := v;
             best_m := m
           end
         end)
      moves;
    Some !best_m
