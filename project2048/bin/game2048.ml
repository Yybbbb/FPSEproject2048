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
    | 0    -> A.(bg black      ++ fg white)
    | 2    -> A.(bg lightyellow ++ fg black)
    | 4    -> A.(bg yellow     ++ fg black)
    | 8    -> A.(bg lightmagenta ++ fg white)
    | 16   -> A.(bg magenta    ++ fg white)
    | 32   -> A.(bg lightred   ++ fg white)
    | 64   -> A.(bg red        ++ fg white)
    | 128  -> A.(bg lightgreen ++ fg black)
    | 256  -> A.(bg green      ++ fg white)
    | 512  -> A.(bg blue       ++ fg white)
    | 1024 -> A.(bg lightcyan  ++ fg black)
    | 2048 -> A.(bg cyan       ++ fg white)
    | _    -> A.(bg lightblue  ++ fg black)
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
let draw_board (board : Board.t) : Notty.image =
  Board.grid board
  |> List.map ~f:draw_row
  |> I.vcat
;;

(* assemble the full screen image *)
let render_state (st : game_state) (status : string): Notty.image =
  let board = st.board in
  let undo_left = Board.undo_remaining board in
  let delete_left = Board.delete_remaining board in
  let swap_left = Board.swap_remaining board in
  I.vcat
    [ I.string A.(fg lightgreen ++ bg black) "2048 in OCaml!"
    ; I.void 0 1
    ; draw_board board
    ; I.void 0 1
    ; I.string A.(fg lightblue ++ bg black) "Use arrows, q=quit, u=undo, d=delete, s=swap (each special can be used 3 times per game), a=AI, +/-=depth"
        ; I.string A.(fg red ++ bg black) (Printf.sprintf "Current Score: %d" (Board.score st.board))  (* REPLACED “Testing123” *)
    ; I.string A. (fg red ++ bg black) (Printf.sprintf "Best Score: %d" (Board.best_score st.board))
    ; I.string A.(fg yellow ++ bg black)
        (Printf.sprintf "Undo left: %d | Delete left: %d | Swap left: %d" undo_left delete_left swap_left)
    ; I.string A.(fg lightgreen ++ bg black) status
    ; I.string A.(fg red ++ bg black)
        (Printf.sprintf "Score: %d  |  AI depth: %d" (Board.score board) st.ai_depth)
    ]
;;

let game_over_screen (state : Board.t) : Notty.image =
  I.vcat
    [ I.string A.(fg red ++ bg black) "GAME OVER!"
    ; I.void 0 1
    ; draw_board state
    ; I.void 0 1
    ; I.string A.(fg lightblue ++ bg black)
        (Printf.sprintf "Final Score: %d" (Board.score state))
    ; I.string A.(fg yellow ++ bg black) "Press q to exit"
    ]


(* read int input from terminal for delete/swap operation *)
let rec read_input (term: Term.t) (state : game_state) (prompt : string) (buffer: string) = 
  let display = prompt ^ buffer in
  let img = render_state state display in
  Term.image term img;

  match Term.event term with
  | `Key (`Enter, _) ->
    if String.is_empty buffer then
      Error "Input cannot be empty"
    else (
      try Ok (Int.of_string buffer) with
      | _ -> Error "Please enter a valid number"
    )
  | `Key (`Backspace, _) -> 
    let new_buffer  = 
      if String.is_empty buffer then buffer
      else String.prefix buffer (String.length buffer - 1)
    in
    read_input term state prompt new_buffer
  | `Key (`ASCII c, _) when Char.is_digit c ->
    read_input term state prompt (buffer ^ String.of_char c)
  | _ -> read_input term state prompt buffer

let read_input_int (term: Term.t) (state : game_state) (prompt : string) = 
  read_input term state prompt ""

let read_input_2int (term: Term.t) (state : game_state) = 
  match read_input_int term state "Swap first psotion (1-16): " with
  | Error msg -> Error msg
  | Ok first -> 
    let prompt = Printf.sprintf "Swap second position (1-16), first=%d: " first in
    (match read_input_int term state prompt with
    | Error msg -> Error msg
    | Ok second -> Ok (first, second))



(* main loop: draw -> wait for event -> update -> repeat *)
let rec main_loop (term : Notty_unix.Term.t) (state : game_state) (status : string): unit =
  let board = state.board in
  (* If no moves are possible, show the game-over screen *)
  if Board.end_game board then (
    Term.image term (game_over_screen board);
    match Term.event term with
    | `Key (`ASCII 'q', _) -> ()
    | _ -> main_loop term state status
  ) else (
    (* Otherwise continue normal gameplay *)
    let img = render_state state status in
    Term.image term img;
    match Term.event term with
    | `Key (`ASCII 'q', _) -> ()
    | `Key (`ASCII 'u', _) ->
        if Board.is_initial_state board then
          main_loop term state "Undo failed: already at initial grid"
        else
          (try
             let b' = Operate.undo board in
             let remaining = Board.undo_remaining b' in
             main_loop term { state with board = b' }
               (Printf.sprintf "Undo to previous grid (%d left)" remaining)
           with
           | Invalid_argument msg -> main_loop term state msg)
    | `Key (`ASCII 'd', _) ->
      (match read_input_int term state "Delete position (1-16): " with
      | Error msg -> main_loop term state msg
      | Ok pos -> 
        try
          let st' = Operate.delete state.board pos in
          let remaining = Board.delete_remaining st' in
          main_loop term {state with board = st'}
            (Printf.sprintf "Delete tile at %d (%d left)" pos remaining)
        with
        | Invalid_argument msg -> main_loop term state msg)
    | `Key (`ASCII 's', _) ->
      (match read_input_2int term state with
      | Error msg -> main_loop term state msg
      | Ok (pos1, pos2) ->
        try
          let st' = Operate.swap state.board pos1 pos2 in
          let remaining = Board.swap_remaining st' in
          main_loop term {state with board = st'}
            (Printf.sprintf "Swapped %d and %d (%d left)" pos1 pos2 remaining)
        with
        | Invalid_argument msg -> main_loop term state msg)

    (* Press 'a' to let the AI choose and execute the best move once *)
    | `Key (`ASCII 'a', _) ->
        (match best_move ~max_depth:state.ai_depth board with
         | None ->
             (* No legal move; keep current state and wait for next input *)
             main_loop term state "AI solver step"
          | Some m ->
            let b', status =
              match m with
              | Left  -> Board.move_left  board, "AI: Left"
              | Right -> Board.move_right board, "AI: Right"
              | Up    -> Board.move_up    board, "AI: Up"
              | Down  -> Board.move_down  board, "AI: Down"
            in
            main_loop term { state with board = b' } status)  
    (* Adjust AI depth: '+' to increase, '-' to decrease *)
    | `Key (`ASCII '+', _) ->
        let new_depth = min 10 (state.ai_depth + 1) in
        main_loop term { state with ai_depth = new_depth } "AI solver step"
    | `Key (`ASCII '-', _) ->
        let new_depth = max 1 (state.ai_depth - 1) in
        main_loop term { state with ai_depth = new_depth } "AI solver step"
    | `Key (`Arrow `Left, _) ->
        let b' = board |> Board.move_left in
        main_loop term { state with board = b' } "Left"
    | `Key (`Arrow `Right, _) ->
        let b' = board |> Board.move_right in
        main_loop term { state with board = b' } "Right"
    | `Key (`Arrow `Up, _) ->
        let b' = board |> Board.move_up in
        main_loop term { state with board = b' } "Up"
    | `Key (`Arrow `Down, _) ->
        let b' = board |> Board.move_down in
        main_loop term { state with board = b' } "Down"
    | `Resize _ ->
        main_loop term state status
    | _ ->
        main_loop term state status
  )




let () =
  let term = Term.create () in
  let initial_board = Board.new_game () in
  let initial_state = { board = initial_board; ai_depth = 3 } in
  main_loop term initial_state "";
  Term.release term
;;
