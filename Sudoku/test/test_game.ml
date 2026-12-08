open OUnit2
open Sudoku

(* One generated puzzle shared by every test. [Game] never modifies it. *)
let sudoku = Puzzles.generate ()
let puzzle = Puzzles.get_puzzle sudoku |> List.map Array.of_list |> Array.of_list
let solution = Puzzles.get_solution sudoku |> List.map Array.of_list |> Array.of_list

(** [first p] is the first (row, col) in reading order where [p row col]. *)
let first p =
  let rec go i =
    if i = 81 then failwith "no such cell"
    else if p (i / 9) (i mod 9) then (i / 9, i mod 9)
    else go (i + 1)
  in
  go 0

let empty_cells =
  List.filter (fun (r, c) -> puzzle.(r).(c) = None)
    (List.init 81 (fun i -> (i / 9, i mod 9)))

let given_rc = first (fun r c -> puzzle.(r).(c) <> None)
let empty_rc = first (fun r c -> puzzle.(r).(c) = None)
let wrong_value (r, c) = (solution.(r).(c) mod 9) + 1

let at (r, c) = Game.select (Game.create sudoku) r c

let tests =
  [
    ( "new game shows the puzzle" >:: fun _ ->
      let g = Game.create sudoku in
      for r = 0 to 8 do
        for c = 0 to 8 do
          let expected =
            match puzzle.(r).(c) with Some n -> Game.Given n | None -> Game.Empty
          in
          assert_equal expected (Game.cell g r c)
        done
      done );
    ( "cursor starts top-left" >:: fun _ ->
      assert_equal (0, 0) (Game.cursor (Game.create sudoku)) );
    ( "elapsed seconds advance across game updates" >:: fun _ ->
      let g = Game.create sudoku in
      let before = Game.elapsed_seconds g in
      Unix.sleepf 0.02;
      let updated = Game.select g 2 3 in
      let after = Game.elapsed_seconds updated in
      assert_bool "timer starts at zero or later" (before >= 0.);
      assert_bool "timer keeps running after an update" (after > before) );
    ( "score uses difficulty, whole seconds, and mistake penalty" >:: fun _ ->
      let g = Game.check (Game.enter (at empty_rc) (wrong_value empty_rc)) in
      let base, target, penalty =
        match Game.difficulty g with
        | AlternateSolver.Easy -> (100, 180, 15)
        | AlternateSolver.Medium -> (250, 360, 25)
        | AlternateSolver.Hard -> (500, 600, 40)
        | AlternateSolver.Expert -> (800, 900, 50)
        | AlternateSolver.Invalid -> assert_failure "generated puzzle is invalid"
      in
      let before = Game.elapsed_whole_seconds g in
      let score = Game.score g in
      let after = Game.elapsed_whole_seconds g in
      let possible_scores =
        List.init (max 1 (after - before + 1)) (fun i ->
            let elapsed = before + i in
            base + max 0 (target - elapsed) - penalty)
      in
      assert_bool "score follows configured formula"
        (List.mem score possible_scores) );
    ( "move stops at edges" >:: fun _ ->
      let g = Game.create sudoku in
      assert_equal (0, 0) (Game.cursor (Game.move g (-1) (-1)));
      assert_equal (8, 8) (Game.cursor (Game.move g 20 20));
      assert_equal (1, 2) (Game.cursor (Game.move g 1 2)) );
    ( "select clamps" >:: fun _ ->
      let g = Game.create sudoku in
      assert_equal (3, 4) (Game.cursor (Game.select g 3 4));
      assert_equal (0, 8) (Game.cursor (Game.select g (-5) 99)) );
    ( "givens cannot be changed" >:: fun _ ->
      let r, c = given_rc in
      let g = at given_rc in
      let before = Game.cell g r c in
      assert_equal before (Game.cell (Game.enter g (wrong_value given_rc)) r c);
      assert_equal before (Game.cell (Game.clear g) r c) );
    ( "entries are unchecked until check" >:: fun _ ->
      let r, c = empty_rc in
      let right = Game.enter (at empty_rc) solution.(r).(c) in
      assert_equal (Game.Unchecked solution.(r).(c)) (Game.cell right r c);
      let v = wrong_value empty_rc in
      let wrong = Game.enter (at empty_rc) v in
      assert_equal (Game.Unchecked v) (Game.cell wrong r c);
      assert_equal 0 (Game.wrong_count wrong);
      assert_equal 1 (Game.unchecked_count wrong) );
    ( "editing a checked cell unchecks it" >:: fun _ ->
      let r, c = empty_rc in
      let g = Game.check (Game.enter (at empty_rc) (wrong_value empty_rc)) in
      let g = Game.enter g solution.(r).(c) in
      assert_equal (Game.Unchecked solution.(r).(c)) (Game.cell g r c);
      assert_equal 0 (Game.wrong_count g);
      assert_equal Game.Empty (Game.cell (Game.clear g) r c) );
    ( "check leaves givens and empty cells alone" >:: fun _ ->
      let g = Game.create sudoku in
      let checked = Game.check g in
      for r = 0 to 8 do
        for c = 0 to 8 do
          assert_equal (Game.cell g r c) (Game.cell checked r c)
        done
      done );
    ( "the clock stops when the puzzle is solved" >:: fun _ ->
      let solved =
        List.fold_left
          (fun g (r, c) -> Game.enter (Game.select g r c) solution.(r).(c))
          (Game.create sudoku) empty_cells
      in
      let at_solve = Game.elapsed_seconds solved in
      Unix.sleepf 0.05;
      assert_equal at_solve (Game.elapsed_seconds solved);
      assert_equal (Game.score solved) (Game.score solved) );
    ( "breaking a solved board restarts the clock" >:: fun _ ->
      let solved =
        List.fold_left
          (fun g (r, c) -> Game.enter (Game.select g r c) solution.(r).(c))
          (Game.create sudoku) empty_cells
      in
      let broken = Game.enter (Game.select solved (fst empty_rc) (snd empty_rc))
          (wrong_value empty_rc) in
      assert_bool "not complete" (not (Game.is_complete broken));
      let before = Game.elapsed_seconds broken in
      Unix.sleepf 0.02;
      assert_bool "running" (Game.elapsed_seconds broken > before) );
    ( "solved without checking" >:: fun _ ->
      let solved =
        List.fold_left
          (fun g (r, c) -> Game.enter (Game.select g r c) solution.(r).(c))
          (Game.create sudoku) empty_cells
      in
      assert_bool "complete" (Game.is_complete solved) );
    ( "correct entry" >:: fun _ ->
      let r, c = empty_rc in
      let g = Game.check (Game.enter (at empty_rc) solution.(r).(c)) in
      assert_equal (Game.Correct solution.(r).(c)) (Game.cell g r c);
      assert_equal 0 (Game.wrong_count g) );
    ( "wrong entry" >:: fun _ ->
      let r, c = empty_rc in
      let v = wrong_value empty_rc in
      let g = Game.check (Game.enter (at empty_rc) v) in
      assert_equal (Game.Wrong v) (Game.cell g r c);
      assert_equal 1 (Game.wrong_count g) );
    ( "mistakes accumulate independently of current wrong cells" >:: fun _ ->
      let r, c = empty_rc in
      let g = Game.check (Game.enter (at empty_rc) (wrong_value empty_rc)) in
      assert_equal 1 (Game.mistakes g);
      let cleared = Game.clear g in
      assert_equal 0 (Game.wrong_count cleared);
      assert_equal 1 (Game.mistakes cleared);
      let corrected = Game.enter cleared solution.(r).(c) in
      assert_equal 1 (Game.mistakes corrected) );
    ( "wrong entries count as mistakes only when checked" >:: fun _ ->
      let g = Game.enter (at empty_rc) (wrong_value empty_rc) in
      assert_equal 0 (Game.mistakes g);
      let g = Game.check g in
      assert_equal 1 (Game.mistakes g);
      assert_equal 1 (Game.mistakes (Game.check g)) );
    ( "a different wrong digit counts again when checked" >:: fun _ ->
      let r, c = empty_rc in
      let other = (solution.(r).(c) + 1) mod 9 + 1 in
      let g = Game.check (Game.enter (at empty_rc) (wrong_value empty_rc)) in
      let g = Game.check (Game.enter g other) in
      assert_equal 2 (Game.mistakes g) );
    ( "correct or invalid entries do not count as mistakes" >:: fun _ ->
      let r, c = empty_rc in
      let g = at empty_rc in
      let g = Game.enter g 0 in
      let g = Game.enter g solution.(r).(c) in
      assert_equal 0 (Game.mistakes g) );
    ( "clear removes entry" >:: fun _ ->
      let r, c = empty_rc in
      let g = Game.clear (Game.enter (at empty_rc) 5) in
      assert_equal Game.Empty (Game.cell g r c) );
    ( "out of range digits ignored" >:: fun _ ->
      let r, c = empty_rc in
      let g = at empty_rc in
      assert_equal Game.Empty (Game.cell (Game.enter g 0) r c);
      assert_equal Game.Empty (Game.cell (Game.enter g 10) r c) );
    ( "old states are unchanged" >:: fun _ ->
      let r, c = empty_rc in
      let g = at empty_rc in
      let _ = Game.enter g 5 in
      assert_equal Game.Empty (Game.cell g r c) );
    ( "complete only when all cells correct" >:: fun _ ->
      let fill g (r, c) v = Game.enter (Game.select g r c) v in
      let g = Game.create sudoku in
      assert_bool "new game not complete" (not (Game.is_complete g));
      let solved =
        List.fold_left (fun g (r, c) -> fill g (r, c) solution.(r).(c)) g empty_cells
      in
      assert_bool "solved" (Game.is_complete solved);
      let broken = fill solved empty_rc (wrong_value empty_rc) in
      assert_bool "one wrong cell" (not (Game.is_complete broken)) );
    ( "hint fills a correct cell and selects it" >:: fun _ ->
      let g, reason = Game.hint (Game.create sudoku) in
      let r, c = Game.cursor g in
      assert_equal (Game.Correct solution.(r).(c)) (Game.cell g r c);
      assert_equal 1 (Game.hints_used g);
      assert_bool "reason is not empty" (reason <> "") );
    ( "hints alone solve the puzzle" >:: fun _ ->
      let rec go g n =
        if Game.is_complete g then (g, n)
        else if n > 81 then assert_failure "too many hints"
        else go (fst (Game.hint g)) (n + 1)
      in
      let g, n = go (Game.create sudoku) 0 in
      assert_equal (List.length empty_cells) n;
      assert_equal n (Game.hints_used g) );
    ( "hint replaces a wrong entry when it reveals" >:: fun _ ->
      let r, c = empty_rc in
      let g = Game.enter (at empty_rc) (wrong_value empty_rc) in
      let rec go g =
        if Game.is_complete g then g else go (fst (Game.hint g))
      in
      let g = go g in
      assert_equal (Game.Correct solution.(r).(c)) (Game.cell g r c);
      assert_equal 0 (Game.wrong_count g) );
    ( "hint on a solved game does nothing" >:: fun _ ->
      let solved =
        List.fold_left
          (fun g (r, c) -> Game.enter (Game.select g r c) solution.(r).(c))
          (Game.create sudoku) empty_cells
      in
      let g, _ = Game.hint solved in
      assert_equal 0 (Game.hints_used g);
      assert_equal (Game.cursor solved) (Game.cursor g) );
    ( "next_step finds the last empty cell" >:: fun _ ->
      let r, c = empty_rc in
      let grid = Array.map (Array.map Option.some) solution in
      grid.(r).(c) <- None;
      match AlternateSolver.next_step grid with
      | Some s ->
          assert_equal (r, c, solution.(r).(c)) (s.row, s.col, s.digit)
      | None -> assert_failure "expected a step" );
    ( "next_step on an empty grid has no step" >:: fun _ ->
      assert_equal None (AlternateSolver.next_step (Array.make_matrix 9 9 None)) );
  ]

let () = run_test_tt_main ("Game" >::: tests)
