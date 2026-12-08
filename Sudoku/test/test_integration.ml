open OUnit2
open Sudoku

(* End-to-end tests: generate a puzzle at each level, play it through
   [Game] the way the UI does (select, enter, hint), then score it and save
   it with [Leaderboard]. Expected cells come from the generator's answer
   key, whose validity is checked in test_Sudoku.ml and test_levels.ml. *)

(* ---------- Helpers ---------- *)

(** [to_grid ll] is the list of rows [ll] as a 2D array. *)
let to_grid ll = Array.of_list (List.map Array.of_list ll)

(** [blanks s] is every ([row], [col]) of puzzle [s] with no clue, in reading
    order. *)
let blanks s =
  let p = to_grid (Puzzles.get_puzzle s) in
  let n = Array.length p in
  List.filter
    (fun (r, c) -> p.(r).(c) = None)
    (List.init (n * n) (fun i -> (i / n, i mod n)))

(** [solution s] is the answer key of [s] as a 2D array. *)
let solution s = to_grid (Puzzles.get_solution s)

(** [fill s g] is [g] with every blank of [s] that is not already correct set to
    its answer, using [Game.select] and [Game.enter]. *)
let fill s g =
  let sol = solution s in
  List.fold_left
    (fun g (r, c) ->
      if Game.cell g r c = Game.Correct sol.(r).(c) then g
      else Game.enter (Game.select g r c) sol.(r).(c))
    g (blanks s)

(** [play level] is [(s, g)], where [s] is a new puzzle at [level] and [g] is a
    finished game of [s] in which the player first types one wrong digit and
    checks, then asks for one hint, then fills in every remaining cell. *)
let play level =
  let s = Puzzles.generate ~level () in
  let sol = solution s in
  let n = Array.length sol in
  let r, c = List.hd (blanks s) in
  let wrong = (sol.(r).(c) mod n) + 1 in
  let g = Game.check (Game.enter (Game.select (Game.create s) r c) wrong) in
  let g, _ = Game.hint g in
  (s, fill s g)

(** [with_temp_path f] is [f path] for a fresh file path that does not yet
    exist. The file is removed afterwards. *)
let with_temp_path f =
  let path = Filename.temp_file "sudoku-integration-" ".tsv" in
  Sys.remove path;
  Fun.protect
    ~finally:(fun () -> if Sys.file_exists path then Sys.remove path)
    (fun () -> f path)

(** [record path name g] is the entry saved for [g], or a test failure if
    [Leaderboard.record_game] rejects it. *)
let record path name g =
  match Leaderboard.record_game ~path ~player_name:name g with
  | Ok entry -> entry
  | Error _ -> assert_failure "a finished game should be recorded"

(* ---------- Tests ---------- *)

(** [full_game level] plays a game at [level] and checks every stage. *)
let full_game level =
  Puzzles.level_name level ^ ": play, score, and save" >:: fun _ ->
  let _, g = play level in
  assert_bool "game is complete" (Game.is_complete g);
  assert_equal ~printer:string_of_int 0 (Game.wrong_count g);
  assert_equal ~printer:string_of_int 1 (Game.mistakes g);
  assert_equal ~printer:string_of_int 1 (Game.hints_used g);
  assert_bool "puzzle was rated" (Game.difficulty g <> AlternateSolver.Invalid);
  with_temp_path (fun path ->
      let entry = record path "Player" g in
      assert_equal ~printer:string_of_int 1 entry.mistakes;
      assert_equal (Game.difficulty g) entry.difficulty;
      assert_equal [ entry ] (Leaderboard.load ~path ()))

(** [hints_only level] checks that hints alone finish a game at [level], one
    correct cell per hint, without counting mistakes. *)
let hints_only level =
  Puzzles.level_name level ^ ": hints alone finish the game" >:: fun _ ->
  let s = Puzzles.generate ~level () in
  let rec go g =
    if Game.is_complete g then g
    else if Game.hints_used g > List.length (blanks s) then
      assert_failure "more hints than blank cells"
    else go (fst (Game.hint g))
  in
  let g = go (Game.create s) in
  assert_equal ~printer:string_of_int
    (List.length (blanks s))
    (Game.hints_used g);
  assert_equal ~printer:string_of_int 0 (Game.mistakes g)

let suite =
  "integration"
  >::: List.map full_game Puzzles.levels
       @ List.map hints_only Puzzles.levels
       @ [
           ( "a game with one cell left cannot be saved until it is filled"
           >:: fun _ ->
             let s = Puzzles.generate ~level:Tiny () in
             let sol = solution s in
             let last_r, last_c =
               List.nth (blanks s) (List.length (blanks s) - 1)
             in
             let g = fill s (Game.create s) in
             let almost = Game.clear (Game.select g last_r last_c) in
             with_temp_path (fun path ->
                 assert_equal (Error Leaderboard.Incomplete_game)
                   (Leaderboard.record_game ~path ~player_name:"Player" almost);
                 let finished = Game.enter almost sol.(last_r).(last_c) in
                 ignore (record path "Player" finished);
                 assert_equal ~printer:string_of_int 1
                   (List.length (Leaderboard.load ~path ()))) );
           ( "games from every level share one leaderboard in score order"
           >:: fun _ ->
             with_temp_path (fun path ->
                 List.iter
                   (fun level ->
                     ignore
                       (record path (Puzzles.level_name level)
                          (snd (play level))))
                   Puzzles.levels;
                 let scores =
                   List.map
                     (fun (e : Leaderboard.entry) -> e.score)
                     (Leaderboard.load ~path ())
                 in
                 assert_equal ~printer:string_of_int
                   (List.length Puzzles.levels)
                   (List.length scores);
                 assert_equal (List.sort (fun a b -> compare b a) scores) scores)
           );
           ( "playing a game does not change its puzzle" >:: fun _ ->
             let s = Puzzles.generate ~level:Medium () in
             let before = Puzzles.get_puzzle s in
             let r, c = List.hd (blanks s) in
             let g = Game.enter (Game.select (Game.create s) r c) 1 in
             ignore (fill s (fst (Game.hint g)));
             assert_equal before (Puzzles.get_puzzle s) );
         ]

let () = run_test_tt_main suite
