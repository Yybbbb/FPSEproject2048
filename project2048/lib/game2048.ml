open Core
open Notty
open Notty_unix

(* draw a single tile with color and padding *)
let draw_tile (n : int) : Notty.image =
  let text = if n = 0 then " " else Int.to_string n in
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
  let cell = I.string style text in
  let padded = cell |> I.hpad 2 2 |> I.vpad 1 1 in
  I.pad ~l:1 ~r:1 ~t:1 ~b:1 padded
;;

(* draw one row of tiles *)
let draw_row (row : int list) : Notty.image =
  row |> List.map ~f:draw_tile |> I.hcat
;;

(* draw the whole 4x4 board *)
let draw_board (b : Board.t) : Notty.image =
  Board.grid b
  |> List.map ~f:draw_row
  |> I.vcat
;;

(* assemble the full screen image *)
let render_state (st : Board.t) : Notty.image =
  I.vcat
    [ I.string A.(fg lightgreen ++ bg black) "2048 in OCaml!"
    ; I.void 0 1
    ; draw_board st
    ; I.void 0 1
    ; I.string A.(fg lightblue ++ bg black) "Use arrow keys to play, q to quit, u to undo (only once)"
    ; I.string A.(fg red ++ bg black) (Printf.sprintf "Score: %d" (Board.score st)) 
    ]
;;

let game_over_screen (t : Board.t) : Notty.image =
  I.vcat
    [ I.string A.(fg red ++ bg black) "GAME OVER!"
    ; I.void 0 1
    ; draw_board t
    ; I.void 0 1
    ; I.string A.(fg lightblue ++ bg black)
        (Printf.sprintf "Final Score: %d" (Board.score t))
    ; I.string A.(fg yellow ++ bg black) "Press q to exit"
    ]

(* main loop: draw -> wait for event -> update -> repeat *)
let rec main_loop (term : Notty_unix.Term.t) (state : Board.t) : unit =
  (* If no moves are possible, show the game-over screen *)
  if Board.end_game state then (
    Term.image term (game_over_screen state);
    match Term.event term with
    | `Key (`ASCII 'q', _) -> ()
    | _ -> main_loop term state
  ) else (
    (* Otherwise continue normal gameplay *)
    let img = render_state state in
    Term.image term img;
    match Term.event term with
    | `Key (`ASCII 'q', _) -> ()
    | `Key (`ASCII 'u', _) ->
        let st' = Board.undo state in
        main_loop term st'
    (* CHANGED: Removed explicit |> Board.add_random_tile calls *)
    | `Key (`Arrow `Left, _) ->
        let st' = Board.move_left state in 
        main_loop term st'
    | `Key (`Arrow `Right, _) ->
        let st' = Board.move_right state in
        main_loop term st'
    | `Key (`Arrow `Up, _) ->
        let st' = Board.move_up state in
        main_loop term st'
    | `Key (`Arrow `Down, _) ->
        let st' = Board.move_down state in
        main_loop term st'
    | `Resize _ ->
        main_loop term state
    | _ ->
        main_loop term state
  )

let () =
  let term = Term.create () in
  let initial = Board.new_game () in
  main_loop term initial;
  Term.release term
;;