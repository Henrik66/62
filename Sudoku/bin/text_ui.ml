(** Line-based terminal mode: type "row col val" to make a move. Used with
    [--text] or when the terminal is not interactive. Originally written by
    Sabrina as the first playable version of the game. *)

open Lwt.Syntax

(** [render_grid grid] prints an n-by-n grid with a border around each
    box. Box shape comes from [Sudoku.Solver.box_dims]. *)
let render_grid grid =
  let n = List.length grid in
  let h, w = Sudoku.Solver.box_dims n in
  let separator =
    "+" ^ String.concat "" (List.init (n / w) (fun _ -> String.make (3 * w) '-' ^ "+"))
  in
  let print_separator () = print_endline separator in
  print_separator ();
  List.iteri
    (fun row_index row ->
      Printf.printf "|";
      List.iteri
        (fun col_index cell ->
          (match cell with
          | None -> Printf.printf " . "
          | Some n -> Printf.printf " %d " n);
          if col_index mod w = w - 1 then Printf.printf "|")
        row;
      Printf.printf "\n";
      if row_index mod h = h - 1 then print_separator ())
    grid;
  flush stdout

let see_solution sudoku =
  let solution =
    Sudoku.Puzzles.get_solution sudoku
    |> List.map (List.map (fun n -> Some n))
  in
  render_grid solution

let render sudoku = Sudoku.Puzzles.get_puzzle sudoku |> render_grid

(* Returns the updated sudoku board (or the original one if the move was invalid) *)
let apply_move sudoku input =
  match String.split_on_char ' ' (String.trim input) with
  | [ r; c; v ] -> (
      try
        let row = int_of_string r in
        let col = int_of_string c in
        let value = int_of_string v in
        let n = Sudoku.Puzzles.size sudoku in
        if row < 0 || row >= n || col < 0 || col >= n then (
          Printf.printf "Row and column must be 0 to %d.\n" (n - 1);
          sudoku)
        else if Sudoku.Puzzles.validate value row col sudoku then
          (Printf.printf "you went row %d, col %d, val %d\n" row col value;
          Sudoku.Puzzles.set value row col sudoku)
        else (
          Printf.printf "Invalid move. Try again.\n";
          sudoku)
      with Failure _ ->
        Printf.printf "Please enter valid numbers.\n";
        sudoku)
  | _ ->
      Printf.printf "Invalid input. Use: row col val\n";
      sudoku

let rec game_loop sudoku =
  render sudoku;
  let* () = Lwt_io.print "\nEnter move (row col val) or 'quit' or 'solution': " in
  let* line_opt = Lwt_io.read_line_opt Lwt_io.stdin in
  match line_opt with

  | None | Some "quit" ->
      Lwt_io.printl "Goodbye!"
  | Some "solution" ->
      see_solution sudoku;
      game_loop sudoku
  | Some input ->
      let updated_sudoku = apply_move sudoku input in
      game_loop updated_sudoku
(** [run sudoku] plays [sudoku] until the player quits or input ends. *)
let run sudoku = game_loop sudoku

