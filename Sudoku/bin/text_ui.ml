(** Line-based terminal mode: type "row col val" to make a move, "check"
    to see which entries are wrong, and "leaderboard" to see saved scores.
    Solving the puzzle asks for a name to save the score under. Used with
    [--text] or when the terminal is not interactive. Originally written by
    Sabrina as the first playable version of the game. *)

open Lwt.Syntax

module Game = Sudoku.Game

(** [render_grid n text] prints an n-by-n grid where cell (r, c) shows
    [text r c] (3 characters), with a border around each box. Box shape
    comes from [Sudoku.Solver.box_dims]. *)
let render_grid n text =
  let h, w = Sudoku.Solver.box_dims n in
  let separator =
    "+" ^ String.concat "" (List.init (n / w) (fun _ -> String.make (3 * w) '-' ^ "+"))
  in
  let print_separator () = print_endline separator in
  print_separator ();
  for r = 0 to n - 1 do
    print_string "|";
    for c = 0 to n - 1 do
      print_string (text r c);
      if c mod w = w - 1 then print_string "|"
    done;
    print_newline ();
    if r mod h = h - 1 then print_separator ()
  done;
  flush stdout

let see_solution sudoku =
  let solution =
    Sudoku.Puzzles.get_solution sudoku |> List.map Array.of_list |> Array.of_list
  in
  render_grid (Array.length solution) (fun r c ->
      Printf.sprintf " %d " solution.(r).(c))

(** [render game] prints the board. Wrong entries found by the last check
    are shown as [*5*]; nothing else says whether an entry is right. *)
let render game =
  render_grid (Game.size game) (fun r c ->
      match Game.cell game r c with
      | Game.Empty -> " . "
      | Game.Wrong n -> Printf.sprintf "*%d*" n
      | Game.Given n | Game.Correct n | Game.Unchecked n -> Printf.sprintf " %d " n)

(** [apply_move game input] is [game] after the move "row col val" in
    [input], where a [val] of 0 clears the cell. Entries are not checked
    here: that waits for the "check" command. Prints a message and returns
    [game] unchanged if [input] is not a valid move. *)
let apply_move game input =
  let n = Game.size game in
  match String.split_on_char ' ' (String.trim input) with
  | [ r; c; v ] -> (
      match (int_of_string_opt r, int_of_string_opt c, int_of_string_opt v) with
      | Some row, Some col, Some value ->
          if row < 0 || row >= n || col < 0 || col >= n then (
            Printf.printf "Row and column must be 0 to %d.\n" (n - 1);
            game)
          else if value < 0 || value > n then (
            Printf.printf "Value must be 1 to %d, or 0 to clear.\n" n;
            game)
          else
            let g = Game.select game row col in
            (match Game.cell g row col with
            | Game.Given _ -> print_endline "That cell is part of the puzzle."
            | _ -> ());
            if value = 0 then Game.clear g else Game.enter g value
      | _ ->
          print_endline "Please enter valid numbers.";
          game)
  | _ ->
      print_endline "Invalid input. Use: row col val";
      game

(** [check game] is [game] with every entry checked, after printing how
    many are wrong. *)
let check game =
  let g = Game.check game in
  (match Game.wrong_count g with
  | 0 -> print_endline "Checked: everything entered so far is correct."
  | 1 -> print_endline "Checked: 1 wrong entry, marked *like this*."
  | k -> Printf.printf "Checked: %d wrong entries, marked *like this*.\n" k);
  g

(** [say s] prints [s] right away. Everything here prints through stdout
    directly, so output from [print_*] and prompts stays in order. *)
let say s =
  print_string s;
  flush stdout;
  Lwt.return_unit

(** [print_leaderboard ?highlight ()] prints the saved scores, marking
    [highlight]'s row with [>]. *)
let print_leaderboard ?highlight () =
  (match Scores.load () with
  | Error why -> print_endline ("Could not read the leaderboard: " ^ why)
  | Ok [] -> print_endline "No scores yet. Solve a puzzle to get on the board."
  | Ok entries ->
      List.iter
        (fun (line, mine) -> print_endline ((if mine then ">" else " ") ^ line))
        (Scores.table ?highlight entries));
  print_endline ("Saved in " ^ Scores.location ());
  flush stdout

(** [save_score game] asks for a name until finished [game] is saved or
    the player enters a blank line (or input ends), then prints the
    leaderboard if it was saved. *)
let rec save_score game =
  let* () =
    say "Your name for the leaderboard (blank to skip): "
  in
  let* line = Lwt_io.read_line_opt Lwt_io.stdin in
  match Option.map String.trim line with
  | None | Some "" -> say "Score not saved.\n"
  | Some name -> (
      match Scores.save ~player_name:name game with
      | Ok entry ->
          print_newline ();
          print_leaderboard ~highlight:entry ();
          Lwt.return_unit
      | Error why ->
          print_endline why;
          flush stdout;
          save_score game)

let rec game_loop sudoku game =
  render game;
  if Game.is_complete game then (
    Printf.printf "Solved! Score: %d\n%!" (Game.score game);
    save_score game)
  else
    let* () =
      say
        "\nEnter move (row col val, val 0 clears) or 'check', 'leaderboard', \
         'solution', 'quit': "
    in
    let* line_opt = Lwt_io.read_line_opt Lwt_io.stdin in
    match Option.map String.trim line_opt with
    | None | Some "quit" -> say "Goodbye!\n"
    | Some "check" -> game_loop sudoku (check game)
    | Some "leaderboard" ->
        print_leaderboard ();
        game_loop sudoku game
    | Some "solution" ->
        see_solution sudoku;
        game_loop sudoku game
    | Some input -> game_loop sudoku (apply_move game input)

(** [run sudoku] plays [sudoku] until the player solves it, quits, or input
    ends. *)
let run sudoku = game_loop sudoku (Game.create sudoku)
