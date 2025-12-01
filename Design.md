### Project Design Proposal:

#### 1. Purpose of the project: 
The purpose of our project is to recreate the game 2048 in OCaml. We plan to implement the game first in the terminal, and then port it over to a webpage implementation using Dream or a similar library. 
We also plan to implement a solver for the game using Reinforcement Planning or a similar algorithm like expectimax.

#### 2. Mock use of the application:
Here is the main UI page of our project. In the “Gaming” mode, the user can play the 2048 game manually using the Left, Right, Up, and Down keys to move all tiles on the grid. In the “AI Solver” mode, users can observe how the Reinforcement Planner plays the game automatically.
At the top, the interface displays the current score for the ongoing game and the best score achieved since the user opened the webpage.
Below, from left to right, are the Undo button, the Swap Two Tiles button, and the Delete Tiles button. On the right, users can use the Reinforcement Planner Hint feature to get a suggestion for the best next move during gameplay.

<p align="center">
  <img src="image/uipage.png" alt="spam" width="300">
</p>

#### 3. A list of libraries you are using or plan to use in your implementation. 
For all non-standard libraries used in the rest of the course you need to have successfully installed the library on all team member computers and have a small demo working to verify the library really works.
The OCaml libraries we are using are:
core
base
stdio
notty
notty.unix
dune
dream (simplest test in web/dream_test)


#### 4. Commented module type declarations (.mli files) which will provide you with an initial specification to code to.
- You can change this later and don’t need every single detail filled out, but it should include as many details as you can think of, and you should try to cover the entire project.
- Include an initial pass at key types and functions needed and a brief comment if the meaning of a function is not clear.


game2048.mli:
```
val draw_tile : int -> Notty.image (*This function draws a single tile with color and padding. It has the mappings of tile value to color and also defines the amount of padding for each tile, so as to make the board grid-like*)
val draw_row : int list -> Notty.image (*this function draws one row of tiles*)
val draw_board : Board.t -> Notty.image (*draws the whole 4x4 board, passes all of the rows in the array to draw_row*)
val render_state : Board.t -> Notty.image (*assembles the whole image of the board, defines strings such as the title page, score and others*)
val main_loop : Notty_unix.Term.t -> Board.t -> unit (*main loop: draw -> wait for event -> update -> repeat*)
```


board.mli:
```
(** The board is a 4x4 grid of ints. 0 means empty. *)
type t
val new_game : unit -> t
(** [new_game ()] is a fresh starting board*)


val grid : t -> int array array
(** [grid b] is the 4x4 matrix for rendering. Not to be mutated outside board.ml. *)
val score : t -> int
val move_left  : t -> t
val move_right : t -> t
val move_up    : t -> t
val move_down  : t -> t
(** Each [move_*] does the following:
   - slide tiles
   - merge equal touching tiles once
   - fill zeros
*)
val add_random_tile : t -> t
(** After a successful move, spawn 2 or 4 in an empty cell.*)
```

operate.mli
```
type msg =
  | New_game
  | Undo
  | Hint               

type model = {
  board : Board.t;
  best  : int;
  rng   : Random.State.t;
}

val init   : ?seed:int -> unit -> model
val update : msg -> model -> model

```

System Architecture for our project:

```
+------------------------+
|  Game State Controller |
+-----------+------------+
            |
            v
+------------------------+
| Expectimax or Reinforcment Learning AI Module   |
+-----------+------------+
            |
    Best Move (Up/Down/Left/Right)
            |
            v
+------------------------+
| Game Board Update Logic|
+------------------------+
```

Expectimax Search Model
We recursively evaluate states in two node types:
Max Node (Player Move):


Consider all legal actions.


Selects action maximizing expected future value.


Chance Node (Random Spawn):


Enumerates all resulting states after placing a 2 or 4.


Computes expected value weighted by spawn probabilities.
The search is cut off at a maximum depth, where the board is evaluated using a heuristic function.


#### 6. An implementation plan: a list of the order in which you will implement features and by what date you hope to have them completed.

### 2048 AI Solver Design (Expectimax)
Goal
Implement an AI agent for 2048 that chooses moves automatically, using a deterministic search algorithm (expectimax) with a heuristic evaluation function, integrated with the existing Board module.

Public API

type Ai.move = Left | Right | Up | Down

Ai.best_move : ?max_depth:int -> ?time_budget:float -> Board.t -> move option

Core Ideas

Search model

Game is modeled as alternating:

Max nodes (player): choose one of {Left, Right, Up, Down}.

Chance nodes (environment): a new tile (2 or 4) spawns at a random empty cell.

We implement expectimax:

Max node: take the move that maximizes expected value.

Chance node: approximate expected value by sampling Board.add_random_tile multiple times.

Heuristic evaluation (eval)

Input: current Board.t.

Components:

Actual score (Board.score).

Empty cell count (more is better).

Smoothness (penalize large differences between neighboring tiles).

Monotonicity (prefer rows/columns that are mostly increasing or decreasing).

Corner max bonus (reward if the largest tile is in a corner).

Output: a float that roughly correlates with how “promising” a board is.

Time control

Use Unix.gettimeofday to implement a time budget per move:

The caller can pass ~time_budget:0.05 for 50ms.

The search functions check the deadline and cut off recursion if time is exceeded, returning the heuristic value.

Parameters

max_depth: controls how far we search (default 3).

chance_samples: number of samples for chance nodes (default 4).

Integration

The AI uses only the existing Board interface:

grid, score, move_*, add_random_tile.

Ai.best_move returns None if there are no legal moves (game over), otherwise returns one of Left | Right | Up | Down.

By Nov 16:
Add more function for gaming like Undo and end the game
debug: Check for fully compressed and don't add random tile if so
Basic solver based on Expectimax
By Nov 23:
Add more function for gaming: delete/swap tiles
webpage construction and UI design 
By Nov 30
UI implementation
Advanced AI solver based on Expectimax
By Dec 3 :
Complete README


You may also include any other information that will make it easier to understand your project.
