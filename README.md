# FPSEproject2048

## Usage
Go into project2048 folder:
```
cd project2048
```
Run test cases
```
dune test
```
Try in terminal:
```
dune exec bin/game2048.exe
```
Play in a webpage:
```
dune exec web/webpage.exe
```

## Completed:

1. All gaming logic and code in bin/game2048.ml and lib/board.ml.
2. All game operation logic and code in lib/operate.ml.
3. The AI solver logic and code based on Expectimax in lib/al.ml.
4. Test cases for both gaming and the AI solver in test/test_project2048.ml.
5. The frontend webpage and UI in web/.

## In progress:

1. Adding usage limits for the operations (undo, delete, and swap).
2. Improving the frontend page such as adding in-game instructions for players.

