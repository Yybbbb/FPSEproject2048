open Lwt.Syntax

module Json = Yojson.Safe
module Util = Yojson.Safe.Util

(* --- STATE TYPES --- *)
(* Holds the global state for the web server (board, AI settings, status text) *)
type ui_state = {
  board : Board.t;
  ai_depth : int;
  status : string;
}

(* --- INITIALIZATION --- *)
let initial_state =
  { board = Board.new_game (); ai_depth = 3; status = "A new 2048 game has started. Have fun!" }

(* Mutable reference to persist state across HTTP requests *)
let state = ref initial_state

(* --- TEMPLATE LOADING --- *)
(* Lazily load the HTML file so we don't read from disk on every request *)
let html_template =
  lazy (
    let template_path =
      Filename.concat (Filename.dirname __FILE__) "template.html"
    in
    let ic = open_in_bin template_path in
    let len = in_channel_length ic in
    let data = really_input_string ic len in
    close_in ic;
    data
  )

(* --- HELPERS --- *)
(* Appends "Game Over" to the status if no moves are left *)
let finalize_status (base_msg:string) (board:Board.t) : string =
  if Board.end_game board then base_msg ^ " | No moves left. Game over." else base_msg

(* Updates the global state reference, allowing partial updates *)
let update_state ?(status = None) ?board ?ai_depth () : unit =
  let current = !state in
  let next_board = Option.value board ~default:current.board in
  let next_depth = Option.value ai_depth ~default:current.ai_depth in
  let status_text =
    match status with
    | Some s -> finalize_status s next_board
    | None -> current.status
  in
  state := { board = next_board; ai_depth = next_depth; status = status_text }

(* Converts the Board state into a JSON object for the frontend *)
let json_of_board (board:Board.t) : Json.t =
  let rows =
    Board.grid board
    |> List.map (fun row -> `List (List.map (fun v -> `Int v) row))
  in
  `Assoc
    [ "grid", `List rows
    ; "score", `Int (Board.score board)
    ; "bestScore", `Int (Board.best_score board)
    ; "aiDepth", `Int (!state).ai_depth
    ; "status", `String (!state).status
    ; "gameOver", `Bool (Board.end_game board)
    ; "canUndo",
      `Bool ((not (Board.is_initial_state board)) && Board.undo_remaining board > 0)
    ; "undoRemaining", `Int (Board.undo_remaining board)
    ; "deleteRemaining", `Int (Board.delete_remaining board)
    ; "swapRemaining", `Int (Board.swap_remaining board)
    ]

(* Sends the current state as a JSON response *)
let respond_state () =
  (!state).board
  |> json_of_board
  |> Json.to_string
  |> Dream.json

(* --- GAME LOGIC HANDLERS --- *)

(* Applies a move function (like Board.move_left), updates state if changed *)
let handle_move (move_fn:Board.t -> Board.t) (label:string) : unit =
  let current = (!state).board in
  let next = move_fn current in
  let message =
    if Board.unchanged current next then "Cannot move in that direction"
    else label
  in
  update_state ~board:next ~status:(Some message) ()

(* Clamps AI depth between 1 and 10 *)
let clamp_depth (depth :int) : int =
  let depth = max 1 depth in
  min 10 depth

(* Runs the AI solver and executes the best move *)
let handle_ai_move () =
  match Al.best_move ~max_depth:(!state).ai_depth (!state).board with
  | None ->
      update_state ~status:(Some "AI: no available move") ()
  | Some direction ->
      let move_fn =
        match direction with
        | Al.Left -> Board.move_left
        | Al.Right -> Board.move_right
        | Al.Up -> Board.move_up
        | Al.Down -> Board.move_down
      in
      handle_move move_fn "AI performed a move"

(* Wrapper for Operate.delete with error handling *)
let delete_tile (pos:int) : unit =
  try
    let next = Operate.delete (!state).board pos in
    let remaining = Board.delete_remaining next in
    update_state
      ~board:next
      ~status:(Some (Printf.sprintf "Cleared tile #%d. Delete left: %d" pos remaining))
      ()
  with
  | Invalid_argument msg ->
      update_state ~status:(Some (Printf.sprintf "Delete failed: %s" msg)) ()

(* Wrapper for Operate.swap with error handling *)
let swap_tiles (pos1:int) (pos2:int) : unit =
  try
    let next = Operate.swap (!state).board pos1 pos2 in
    let remaining = Board.swap_remaining next in
    update_state
      ~board:next
      ~status:(Some (Printf.sprintf "Swapped tiles %d and %d. Swap left: %d" pos1 pos2 remaining))
      ()
  with
  | Invalid_argument msg ->
      update_state ~status:(Some (Printf.sprintf "Swap failed: %s" msg)) ()


(* --- ROUTE HANDLERS --- *)

(* Serve the HTML page *)
let main_page (_req : Dream.request) : Dream.response Lwt.t =
  Dream.html (Lazy.force html_template)

(* API: Get current state *)
let get_state _req = respond_state ()

(* Helper to extract an integer field from JSON *)
let parse_int_field (name : string) (json : Json.t) : int option =
  match Util.member name json with
  | `Null -> None
  | v -> (try Some (Util.to_int v) with _ -> None)

(* API: Handle actions (moves, restart, undo, AI, etc.) *)
let handle_action (req : Dream.request) : Dream.response Lwt.t =
  let* body = Dream.body req in
  let json =
    if String.trim body = "" then `Assoc [] else Json.from_string body
  in
  match Util.member "action" json with
  | `String action -> (
      (match action with
       (* Standard Moves *)
       | "move_left" -> handle_move Board.move_left "Moved left"
       | "move_right" -> handle_move Board.move_right "Moved right"
       | "move_up" -> handle_move Board.move_up "Moved up"
       | "move_down" -> handle_move Board.move_down "Moved down"
       
       (* Game Control *)
       | "restart" ->
           let next = Board.restart (!state).board in
           update_state ~board:next ~status:(Some "Game restarted. Best score preserved.") ()
       | "fresh" ->
           state := initial_state
       | "undo" ->
           let board = (!state).board in
           if Board.is_initial_state board then
             update_state ~status:(Some "Undo failed: already at initial grid") ()
           else
             (try
                let next = Operate.undo board in
                let remaining = Board.undo_remaining next in
                update_state
                  ~board:next
                  ~status:(Some (Printf.sprintf "Undid last move. Undo left: %d" remaining))
                  ()
              with
              | Invalid_argument msg ->
                  update_state ~status:(Some (Printf.sprintf "Undo failed: %s" msg)) ())
       
       (* AI Controls *)
       | "ai" -> handle_ai_move ()
       | "depth_inc" ->
           let new_depth = clamp_depth ((!state).ai_depth + 1) in
           update_state ~ai_depth:new_depth ~status:(Some (Printf.sprintf "AI depth: %d" new_depth)) ()
       | "depth_dec" ->
           let new_depth = clamp_depth ((!state).ai_depth - 1) in
           update_state ~ai_depth:new_depth ~status:(Some (Printf.sprintf "AI depth: %d" new_depth)) ()
       | "set_depth" ->
           (match parse_int_field "depth" json with
            | None -> update_state ~status:(Some "Depth field is required") ()
            | Some depth ->
                let depth = clamp_depth depth in
                update_state ~ai_depth:depth ~status:(Some (Printf.sprintf "AI depth: %d" depth)) ())
       
       (* Special Operations *)
       | "delete" ->
           let pos_field =
             match parse_int_field "position" json with
             | Some p -> Some p
             | None -> parse_int_field "pos" json
           in
           (match pos_field with
            | None -> update_state ~status:(Some "Provide the tile pos to clear (1-16).") ()
            | Some pos -> delete_tile pos)
       | "swap" ->
           (match parse_int_field "first" json, parse_int_field "second" json with
            | Some a, Some b -> swap_tiles a b
            | _ ->
                update_state ~status:(Some "Swap requires both first and second poss.") ())
       | _ ->
           update_state ~status:(Some "Unknown action") ());
      respond_state ())
  | _ -> Dream.respond ~status:`Bad_Request "Missing action field"


(* --- SERVER ENTRY POINT --- *)
let () =
  Dream.run
  @@ Dream.logger
  @@ Dream.memory_sessions
  @@ Dream.router
       [ Dream.get "/" main_page
       ; Dream.get "/state" get_state
       ; Dream.post "/action" handle_action
       ]
