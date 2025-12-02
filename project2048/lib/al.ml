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


(* ---------- Heuristic evaluation (purely functional, list-based) ---------- *)

(* 1) Empty cells: more empty cells is good. *)
let empty_cells_score (g : int list list) : float =
  let empties =
    List.fold_left
      (fun acc row ->
         acc
         + List.fold_left
             (fun acc v -> if v = 0 then acc + 1 else acc)
             0 row)
      0 g
  in
  1000. *. float_of_int empties

(* Helper: transpose a non-empty rectangular matrix represented as list of rows. *)
let rec transpose (m : 'a list list) : 'a list list =
  match m with
  | [] -> []
  | [] :: _ -> []
  | rows ->
      let heads = List.map List.hd rows in
      let tails = List.map List.tl rows in
      heads :: transpose tails

(* Helper: penalty for adjacent differences in a one-dimensional list. *)
let adj_penalty (row : int list) : int =
  let rec aux acc = function
    | x :: (y :: _ as tl) ->
        let acc' =
          if x = 0 || y = 0 then acc
          else acc + abs (x - y)
        in
        aux acc' tl
    | _ -> acc
  in
  aux 0 row

(* 2) Smoothness: penalize large differences between neighbors in rows and columns. *)
let smoothness (g : int list list) : float =
  let rows = g in
  let cols = transpose g in
  let total_row =
    List.fold_left (fun acc r -> acc + adj_penalty r) 0 rows
  in
  let total_col =
    List.fold_left (fun acc c -> acc + adj_penalty c) 0 cols
  in
  float_of_int (-(total_row + total_col))

(* 3) Monotonicity: prefer rows/cols that are consistently increasing or decreasing. *)
let monotonicity (g : int list list) : float =
  let score_for_line (line : int list) : int =
    let rec aux inc dec = function
      | x :: (y :: _ as tl) ->
          if x <= y then aux (inc + 1) dec tl
          else aux inc (dec + 1) tl
      | _ -> max inc dec
    in
    aux 0 0 line
  in
  let rows = g in
  let cols = transpose g in
  let row_score =
    List.fold_left (fun acc r -> acc + score_for_line r) 0 rows
  in
  let col_score =
    List.fold_left (fun acc c -> acc + score_for_line c) 0 cols
  in
  10. *. float_of_int (row_score + col_score)

(* 4) Corner max bonus: encourage the largest tile to sit in a corner. *)
let corner_max_bonus (g : int list list) : float =
  let maxv =
    List.fold_left
      (fun acc row ->
         List.fold_left (fun acc v -> if v > acc then v else acc) acc row)
      0 g
  in
  match g with
  | [] -> 0.
  | first_row :: _ ->
      let last_row = List.(rev g |> hd) in
      let corners =
        match first_row, last_row with
        | [], _ | _, [] -> []
        | fr, lr ->
            let first = List.hd fr in
            let last = List.(rev fr |> hd) in
            let first_bottom = List.hd lr in
            let last_bottom = List.(rev lr |> hd) in
            [ first; last; first_bottom; last_bottom ]
      in
      if List.exists (fun v -> v = maxv) corners then 20000. else 0.

(* Combine everything + actual score as a base. *)
let eval (b : t) : float =
  let g = grid b in
  let s_score = float_of_int (score b) in
  s_score
  +. empty_cells_score g
  +. smoothness g
  +. monotonicity g
  +. corner_max_bonus g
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
