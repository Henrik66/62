open OUnit2
open Sudoku

(* Edge cases for Game, Leaderboard, Puzzles, and Solver that the other
   test files do not cover. Expected results come from the specifications
   in the .mli files. *)

(* ---------- Helpers ---------- *)

(** [to_grid ll] is the list of rows [ll] as a 2D array. *)
let to_grid ll = Array.of_list (List.map Array.of_list ll)

(* One 9x9 puzzle shared by the Game tests. [Game] never modifies it. *)
let sudoku = Puzzles.generate ()
let puzzle = to_grid (Puzzles.get_puzzle sudoku)
let solution = to_grid (Puzzles.get_solution sudoku)

(** [first p] is the first ([row], [col]) in reading order with [p row col].
    Requires: such a cell exists. *)
let first p =
  List.find (fun (r, c) -> p r c) (List.init 81 (fun i -> (i / 9, i mod 9)))

let blank = first (fun r c -> puzzle.(r).(c) = None)
let given = first (fun r c -> puzzle.(r).(c) <> None)

(** [answer (r, c)] is the correct digit at ([r], [c]). *)
let answer (r, c) = solution.(r).(c)

(** [wrong rc] is a digit in 1..9 that is not [answer rc]. *)
let wrong rc = (answer rc mod 9) + 1

(** [at (r, c)] is a new game of [sudoku] with ([r], [c]) selected. *)
let at (r, c) = Game.select (Game.create sudoku) r c

(** [raises_invalid_arg f] is [true] if [f ()] raises [Invalid_argument]. *)
let raises_invalid_arg f =
  match f () with _ -> false | exception Invalid_argument _ -> true

(** [with_temp_dir f] is [f dir] for a new empty directory [dir], which is
    deleted with everything in it afterwards. *)
let with_temp_dir f =
  let dir = Filename.temp_dir "sudoku-edge-" "" in
  let rec remove path =
    if Sys.is_directory path then (
      Array.iter (fun e -> remove (Filename.concat path e)) (Sys.readdir path);
      Sys.rmdir path)
    else Sys.remove path
  in
  Fun.protect ~finally:(fun () -> remove dir) (fun () -> f dir)

(** [write path lines] replaces the contents of [path] with [lines], one per
    line. *)
let write path lines =
  let oc = open_out path in
  List.iter (fun l -> output_string oc (l ^ "\n")) lines;
  close_out oc

let header = "sudoku-leaderboard-v1"

(** [solved ()] is a finished game of [sudoku] with no mistakes. *)
let solved () =
  List.fold_left
    (fun g (r, c) ->
      if puzzle.(r).(c) = None then
        Game.enter (Game.select g r c) solution.(r).(c)
      else g)
    (Game.create sudoku)
    (List.init 81 (fun i -> (i / 9, i mod 9)))

(* ---------- Game ---------- *)

let game_tests =
  [
    ( "typing a wrong digit over a correct one counts a mistake" >:: fun _ ->
      let r, c = blank in
      let g = Game.check (Game.enter (at blank) (answer blank)) in
      let g = Game.check (Game.enter g (wrong blank)) in
      assert_equal (Game.Wrong (wrong blank)) (Game.cell g r c);
      assert_equal ~printer:string_of_int 1 (Game.mistakes g) );
    ( "each incorrect entry counts, even the same digit twice" >:: fun _ ->
      let g = Game.check (Game.enter (at blank) (wrong blank)) in
      let g = Game.check (Game.enter g (wrong blank)) in
      assert_equal ~printer:string_of_int 2 (Game.mistakes g);
      assert_equal ~printer:string_of_int 1 (Game.wrong_count g) );
    ( "typing on a given is not a mistake" >:: fun _ ->
      assert_equal ~printer:string_of_int 0
        (Game.mistakes (Game.check (Game.enter (at given) (wrong given)))) );
    ( "clearing an empty cell changes nothing" >:: fun _ ->
      let r, c = blank in
      let g = Game.clear (at blank) in
      assert_equal Game.Empty (Game.cell g r c);
      assert_equal ~printer:string_of_int 0 (Game.mistakes g) );
    ( "hints never lower the mistake count" >:: fun _ ->
      let rec finish g =
        if Game.is_complete g then g else finish (fst (Game.hint g))
      in
      let g = finish (Game.check (Game.enter (at blank) (wrong blank))) in
      assert_equal ~printer:string_of_int 1 (Game.mistakes g) );
    ( "elapsed_whole_seconds is elapsed_seconds rounded down" >:: fun _ ->
      let g = Game.create sudoku in
      let before = Game.elapsed_seconds g in
      let whole = Game.elapsed_whole_seconds g in
      let after = Game.elapsed_seconds g in
      assert_bool "never negative" (whole >= 0);
      assert_bool "rounded down"
        (int_of_float before <= whole && whole <= int_of_float after) );
    ( "score never rises as time passes" >:: fun _ ->
      let g = solved () in
      let scores =
        List.map
          (Game.score_at_elapsed_seconds g)
          [ 0; 1; 60; 600; 3600; 1_000_000 ]
      in
      assert_equal (List.sort (fun a b -> compare b a) scores) scores );
    ( "each mistake lowers the score" >:: fun _ ->
      let score_with k =
        let g = ref (at blank) in
        for _ = 1 to k do
          g := Game.check (Game.enter !g (wrong blank))
        done;
        Game.score_at_elapsed_seconds !g 0
      in
      assert_bool "one mistake costs points" (score_with 1 < score_with 0);
      assert_bool "two cost more than one" (score_with 2 < score_with 1) );
    ( "negative elapsed time is rejected" >:: fun _ ->
      assert_bool "raises Invalid_argument"
        (raises_invalid_arg (fun () ->
             Game.score_at_elapsed_seconds (Game.create sudoku) (-1))) );
  ]

(* ---------- Leaderboard ---------- *)

let leaderboard_tests =
  [
    ( "ties are broken by time, then mistakes, then name" >:: fun _ ->
      with_temp_dir (fun dir ->
          let path = Filename.concat dir "board.tsv" in
          write path
            [
              header;
              "Cy\teasy\t300\t10\t0";
              "Bo\teasy\t300\t5\t2";
              "Ed\thard\t500\t99\t9";
              "Al\teasy\t300\t5\t2";
              "Di\teasy\t300\t5\t1";
            ];
          assert_equal ~printer:(String.concat " ")
            [ "Ed"; "Di"; "Al"; "Bo"; "Cy" ]
            (List.map
               (fun (e : Leaderboard.entry) -> e.player_name)
               (Leaderboard.load ~path ()))) );
    ( "a header with no records is an empty leaderboard" >:: fun _ ->
      with_temp_dir (fun dir ->
          let path = Filename.concat dir "board.tsv" in
          write path [ header ];
          assert_equal [] (Leaderboard.load ~path ())) );
    ( "malformed files raise Invalid_argument" >:: fun _ ->
      with_temp_dir (fun dir ->
          let path = Filename.concat dir "board.tsv" in
          List.iter
            (fun (what, lines) ->
              write path lines;
              assert_bool what
                (raises_invalid_arg (fun () -> Leaderboard.load ~path ())))
            [
              ("empty file", []);
              ("missing field", [ header; "Al\teasy\t300\t5" ]);
              ("extra field", [ header; "Al\teasy\t300\t5\t0\tx" ]);
              ("score not a number", [ header; "Al\teasy\tlots\t5\t0" ]);
              ("negative time", [ header; "Al\teasy\t300\t-5\t0" ]);
              ("negative mistakes", [ header; "Al\teasy\t300\t5\t-1" ]);
              ("unknown difficulty", [ header; "Al\timpossible\t300\t5\t0" ]);
              ("cut-off escape", [ header; "Al%2\teasy\t300\t5\t0" ]);
              ("bad escape digit", [ header; "Al%ZZ\teasy\t300\t5\t0" ]);
            ]) );
    ( "the same player can have several records" >:: fun _ ->
      with_temp_dir (fun dir ->
          let path = Filename.concat dir "board.tsv" in
          let g = solved () in
          ignore (Leaderboard.record_game ~path ~player_name:"Ann" g);
          ignore (Leaderboard.record_game ~path ~player_name:"Ann" g);
          assert_equal ~printer:string_of_int 2
            (List.length (Leaderboard.load ~path ()))) );
    ( "names with accents, emoji, and punctuation are kept exactly" >:: fun _ ->
      with_temp_dir (fun dir ->
          let path = Filename.concat dir "board.tsv" in
          let name = "Zoë O'Brien-Lee 🙂" in
          ignore (Leaderboard.record_game ~path ~player_name:name (solved ()));
          match Leaderboard.load ~path () with
          | [ e ] -> assert_equal ~printer:Fun.id name e.player_name
          | _ -> assert_failure "expected one record") );
    ( "missing folders are created when saving" >:: fun _ ->
      with_temp_dir (fun dir ->
          let path =
            Filename.concat
              (Filename.concat (Filename.concat dir "a") "b")
              "board.tsv"
          in
          assert_bool "saved"
            (Result.is_ok
               (Leaderboard.record_game ~path ~player_name:"Ann" (solved ())));
          assert_bool "file exists" (Sys.file_exists path)) );
    (* OUnit fails a test that changes the environment, and OCaml cannot
       unset a variable, so this checks the branch the current environment
       selects instead of setting XDG_DATA_HOME. *)
    ( "default_path uses XDG_DATA_HOME, else HOME/.local/share" >:: fun _ ->
      let data_home =
        match Sys.getenv_opt "XDG_DATA_HOME" with
        | Some d when d <> "" -> d
        | _ -> Sys.getenv "HOME" ^ "/.local/share"
      in
      assert_equal ~printer:Fun.id
        (data_home ^ "/sudoku/leaderboard.tsv")
        (Leaderboard.default_path ()) );
  ]

(* ---------- Puzzles and Solver ---------- *)

let puzzle_tests =
  [
    ( "every level name maps back to its level; other names do not" >:: fun _ ->
      List.iter
        (fun l ->
          assert_equal (Some l) (Puzzles.level_of_string (Puzzles.level_name l)))
        Puzzles.levels;
      List.iter
        (fun s -> assert_equal ~msg:s None (Puzzles.level_of_string s))
        [ ""; " easy"; "easy "; "medum" ] );
    ( "box_dims rejects sizes below 1" >:: fun _ ->
      List.iter
        (fun n ->
          assert_bool (string_of_int n)
            (raises_invalid_arg (fun () -> Solver.box_dims n)))
        [ 0; -3 ] );
  ]

let () =
  run_test_tt_main
    ("edge cases" >::: game_tests @ leaderboard_tests @ puzzle_tests)
