open Core
open Notty
open Notty_unix
open Al

type game_state = {
  board : Board.t;
  ai_depth : int;
}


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
let render_state (st : game_state) : Notty.image =
  let b = st.board in
  I.vcat
    [ I.string A.(fg lightgreen ++ bg black) "2048 in OCaml!"
    ; I.void 0 1
    ; draw_board b
    ; I.void 0 1
    ; I.string A.(fg lightblue ++ bg black) "Use arrow keys to play, q to quit, u to undo (only once), a = AI move, +/- = depth"
    ; I.string A.(fg red ++ bg black)
        (Printf.sprintf "Score: %d  |  AI depth: %d" (Board.score b) st.ai_depth)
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


(* TODO:
1. Test cases
1. Improve the variable names to more meaningful ones
1. Indication for direction of movement
2. End game 
3. Check for fully compressed and don't add random tile if so
4. best score
5. delete / swap tiles
6. scale 5*5 
7. test cases*)

(* main loop: draw -> wait for event -> update -> repeat *)
let rec main_loop (term : Notty_unix.Term.t) (state : game_state) : unit =
  let board = state.board in
  (* If no moves are possible, show the game-over screen *)
  if Board.end_game board then (
    Term.image term (game_over_screen board);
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
        let b' = Board.undo board in
        main_loop term { state with board = b' }
    (* Press 'a' to let the AI choose and execute the best move once *)
    | `Key (`ASCII 'a', _) ->
        (match best_move ~max_depth:state.ai_depth board with
         | None ->
             (* No legal move; keep current state and wait for next input *)
             main_loop term state
         | Some m ->
             let b' =
               match m with
               | Left  -> Board.move_left  board
               | Right -> Board.move_right board
               | Up    -> Board.move_up    board
               | Down  -> Board.move_down  board
             in
             main_loop term { state with board = b' })
    (* Adjust AI depth: '+' to increase, '-' to decrease *)
    | `Key (`ASCII '+', _) ->
        let new_depth = min 10 (state.ai_depth + 1) in
        main_loop term { state with ai_depth = new_depth }
    | `Key (`ASCII '-', _) ->
        let new_depth = max 1 (state.ai_depth - 1) in
        main_loop term { state with ai_depth = new_depth }
    | `Key (`Arrow `Left, _) ->
        let b' = board |> Board.move_left in
        main_loop term { state with board = b' }
    | `Key (`Arrow `Right, _) ->
        let b' = board |> Board.move_right in
        main_loop term { state with board = b' }
    | `Key (`Arrow `Up, _) ->
        let b' = board |> Board.move_up in
        main_loop term { state with board = b' }
    | `Key (`Arrow `Down, _) ->
        let b' = board |> Board.move_down in
        main_loop term { state with board = b' }
    | `Resize _ ->
        main_loop term state
    | _ ->
        main_loop term state
  )




let () =
  let term = Term.create () in
  let initial_board = Board.new_game () in
  let initial_state = { board = initial_board; ai_depth = 3 } in
  main_loop term initial_state;
  Term.release term
;;
