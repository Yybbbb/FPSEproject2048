open Core
open Notty
open Notty_unix

(* draw a single tile with color and padding *)
let draw_tile (n : int) : Notty.image =
  let text =
    if n = 0 then " "
    else Int.to_string n
  in

  (* pick text/background style based on the tile value *)
  let style =
    match n with
    | 0   -> A.(bg black ++ fg white)
    | 2   -> A.(bg lightyellow ++ fg black)
    | 4   -> A.(bg yellow ++ fg black)
    | 8   -> A.(bg lightmagenta ++ fg white)
    | 16  -> A.(bg magenta ++ fg white)
    | 32  -> A.(bg lightred ++ fg white)
    | 64  -> A.(bg red ++ fg white)
    | _   -> A.(bg lightblue ++ fg black)
  in

  
  (* base image showing the number *)
  let cell = I.string style text in

  (* add internal padding: hpad left right, then vpad top bottom *)
  let padded =
    cell
    |> I.hpad 2 2
    |> I.vpad 1 1
  in

  (* add outer padding so tiles don't touch each other *)
  I.pad ~l:1 ~r:1 ~t:1 ~b:1 padded
;;

(* draw one row of tiles *)
let draw_row (row : int list) : Notty.image =
  row
  |> List.map ~f:draw_tile
  |> I.hcat
;;

(* draw the whole 4x4 board *)
let draw_board (b : Board.t) : Notty.image =
  Board.grid b
  |> Array.to_list
  |> List.map ~f:(fun arr -> Array.to_list arr |> draw_row)
  |> I.vcat
;;

(* assemble the full screen image *)
let render_state (st : Board.t) : Notty.image =
  I.vcat
    [ I.string A.(fg lightgreen ++ bg black)
        "2048 in OCaml (press q to quit)"
    ; I.void 0 1
    ; draw_board st
    ; I.void 0 1
    ; I.string A.(fg lightblue)
        "Use arrow keys to move (stubbed), q to quit"
    ]
;;


(* TODO:
1. Undo key
2. total score / best score
3. delete / swap tiles
4. scale 5*5 *)


(* main loop: draw -> wait for event -> update -> repeat *)
let rec main_loop (term : Notty_unix.Term.t) (state : Board.t) : unit =
  (* render current state *)
  let img = render_state state in
  Term.image term img;

  (* wait for keyboard / resize / etc *)
  match Term.event term with
  | `Key (`ASCII 'q', _) ->
      ()  (* quit *)
  | `Key (`Arrow `Left, _) ->
      let st' = state |> Board.move_left  |> Board.add_random_tile in
      main_loop term st'
  | `Key (`Arrow `Right, _) ->
      let st' = state |> Board.move_right |> Board.add_random_tile in
      main_loop term st'
  | `Key (`Arrow `Up, _) ->
      let st' = state |> Board.move_up    |> Board.add_random_tile in
      main_loop term st'
  | `Key (`Arrow `Down, _) ->
      let st' = state |> Board.move_down  |> Board.add_random_tile in
      main_loop term st'
  | `Resize _ ->
      (* just redraw same state *)
      main_loop term state
  | _ ->
      (* ignore any other input *)
      main_loop term state
;;

let () =
  (* create terminal *)
  let term = Term.create () in
  (* start state *)
  let initial = Board.new_game () in
  (* run loop *)
  main_loop term initial;
  (* cleanup terminal on exit *)
  Term.release term
;;
