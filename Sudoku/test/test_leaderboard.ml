open OUnit2
open Sudoku

let sudoku = Puzzles.generate ()
let puzzle = Puzzles.get_puzzle sudoku |> List.map Array.of_list |> Array.of_list
let solution = Puzzles.get_solution sudoku |> List.map Array.of_list |> Array.of_list

let empty_cells =
  List.filter (fun (r, c) -> puzzle.(r).(c) = None)
    (List.init 81 (fun i -> (i / 9, i mod 9)))

let empty_rc = List.hd empty_cells
let wrong_value (r, c) = (solution.(r).(c) mod 9) + 1

let solve_with mistake =
  let g = Game.create sudoku in
  let g =
    if mistake then
      let r, c = empty_rc in
      Game.check (Game.enter (Game.select g r c) (wrong_value empty_rc))
    else g
  in
  List.fold_left
    (fun g (r, c) -> Game.enter (Game.select g r c) solution.(r).(c))
    g empty_cells

let with_temp_path f =
  let path = Filename.temp_file "sudoku-leaderboard-test-" ".tsv" in
  Sys.remove path;
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
    (fun () -> f path)

let record path player_name game =
  match Leaderboard.record_game ~path ~player_name game with
  | Ok entry -> entry
  | Error _ -> assert_failure "completed game should be recorded"

let tests =
  [
    ( "missing storage file is an empty leaderboard" >:: fun _ ->
      with_temp_path (fun path ->
          assert_equal [] (Leaderboard.load ~path ())) );
    ( "malformed storage is reported" >:: fun _ ->
      with_temp_path (fun path ->
          let channel = open_out path in
          output_string channel "not a leaderboard\n";
          close_out channel;
          assert_raises
            (Invalid_argument
               "Leaderboard: unsupported or malformed file header")
            (fun () -> Leaderboard.load ~path ())) );
    ( "incomplete games are not recorded" >:: fun _ ->
      with_temp_path (fun path ->
          let result =
            Leaderboard.record_game ~path ~player_name:"Player"
              (Game.create sudoku)
          in
          assert_equal (Error Leaderboard.Incomplete_game) result;
          assert_equal [] (Leaderboard.load ~path ())) );
    ( "completed game record persists escaped name and score data" >:: fun _ ->
      with_temp_path (fun path ->
          let game = solve_with false in
          let entry = record path "  A % Player  " game in
          assert_equal "A % Player" entry.player_name;
          assert_equal (Game.difficulty game) entry.difficulty;
          assert_equal (Game.mistakes game) entry.mistakes;
          assert_equal entry.score
            (Game.score_at_elapsed_seconds game entry.elapsed_seconds);
          assert_equal [ entry ] (Leaderboard.load ~path ())) );
    ( "leaderboard orders higher scores first" >:: fun _ ->
      with_temp_path (fun path ->
          let with_mistake = solve_with true in
          let clean = solve_with false in
          let lower = record path "Mistake" with_mistake in
          let higher = record path "Clean" clean in
          assert_bool "mistake penalty lowers score" (higher.score > lower.score);
          match Leaderboard.load ~path () with
          | first :: second :: [] ->
              assert_equal "Clean" first.player_name;
              assert_equal "Mistake" second.player_name
          | _ -> assert_failure "expected both completed games") );
    ( "blank and control-character names are rejected" >:: fun _ ->
      with_temp_path (fun path ->
          let game = solve_with false in
          assert_equal
            (Error Leaderboard.Empty_player_name)
            (Leaderboard.record_game ~path ~player_name:"  " game);
          assert_equal
            (Error Leaderboard.Invalid_player_name)
            (Leaderboard.record_game ~path ~player_name:"Bad\nName" game);
          assert_equal [] (Leaderboard.load ~path ())) );
  ]

let () = run_test_tt_main ("Leaderboard" >::: tests)
