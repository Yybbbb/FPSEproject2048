# Functional Programming: 2048 in OCaml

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
6. Per-game usage limits (3 per game) for undo/delete/swap with remaining counts shown in both CLI and web UIs.

## Terminal User Interface:
<img width="700" height="557" alt="image" src="https://github.com/user-attachments/assets/d9b6205f-226d-4d0b-abdb-49c79069176b" />

## Web User Interface:
<img width="462" height="636" alt="image" src="https://github.com/user-attachments/assets/84c9280a-5291-4dfa-b527-443695166c8b" />

## Test Coverage:
<img width="462" height="422" alt="image" src="https://github.com/user-attachments/assets/f7547ec1-3f27-4a70-ba9b-ad368dd7d6b4" />

