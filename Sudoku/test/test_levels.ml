(* Tests for difficulty levels and the smaller 4x4 and 6x6 boards. *)
open OUnit2
open Sudoku

let to_grid ll = Array.of_list (List.map Array.of_list ll)

(** [solution_ok n g] is [true] if every row, column, and box of the
    n-by-n grid [g] holds 1..n exactly once. Box shape is written out by
    hand here (not taken from [Solver.box_dims]) so the test does not trust
    the code it is testing. *)
let solution_ok n g =
  let h, w = match n with 4 -> (2, 2) | 6 -> (2, 3) | 9 -> (3, 3) | _ -> assert false in
  let full = List.init n (fun i -> i + 1) in
  let ok cells = List.sort compare cells = full in
  let idx = List.init n Fun.id in
  let box b =
    let r0 = b / (n / w) * h and c0 = b mod (n / w) * w in
    List.map (fun k -> g.(r0 + (k / w)).(c0 + (k mod w))) idx
  in
  List.for_all
    (fun i ->
      ok (Array.to_list g.(i))
      && ok (List.map (fun r -> g.(r).(i)) idx)
      && ok (box i))
    idx

(* Each level is generated several times because generation is random. *)
let level_tests level =
  let name = Puzzles.level_name level in
  let n = Puzzles.size_of_level level in
  [
    ( name ^ ": right size, valid answer key, exactly one solution" >:: fun _ ->
      for _ = 1 to 10 do
        let s = Puzzles.generate ~level () in
        assert_equal ~printer:string_of_int n (Puzzles.size s);
        assert_equal level (Puzzles.level s);
        assert_bool "rep_ok" (Puzzles.rep_ok s);
        assert_bool "solution breaks a rule" (solution_ok n (to_grid (Puzzles.get_solution s)));
        assert_equal ~printer:string_of_int 1
          (Solver.count_solutions (to_grid (Puzzles.get_puzzle s)))
      done );
    ( name ^ ": clue count matches the level" >:: fun _ ->
      for _ = 1 to 10 do
        let s = Puzzles.generate ~level () in
        let clues = Puzzles.clue_count s in
        match Puzzles.clue_target level with
        | 0 ->
            (* "As few as possible": removing any one remaining clue must
               break uniqueness. *)
            let p = to_grid (Puzzles.get_puzzle s) in
            for r = 0 to n - 1 do
              for c = 0 to n - 1 do
                match p.(r).(c) with
                | None -> ()
                | Some d ->
                    p.(r).(c) <- None;
                    assert_bool "a clue could still be removed"
                      (Solver.count_solutions p <> 1);
                    p.(r).(c) <- Some d
              done
            done
        | target -> assert_equal ~printer:string_of_int target clues
      done );
  ]

let rated p =
  AlternateSolver.grade_puzzle (to_grid (Puzzles.get_puzzle p))

let generator_tests =
  [
    ( "levels go from small boards to 9x9 and never exceed 9x9" >:: fun _ ->
      assert_equal [ 4; 6; 9; 9; 9; 9 ] (List.map Puzzles.size_of_level Puzzles.levels) );
    ( "9x9 levels keep fewer clues as they get harder" >:: fun _ ->
      let avg level =
        let total = ref 0 in
        for _ = 1 to 10 do
          total := !total + Puzzles.clue_count (Puzzles.generate ~level ())
        done;
        !total / 10
      in
      let e = avg Easy and m = avg Medium and h = avg Hard in
      assert_bool (Printf.sprintf "easy %d > medium %d > hard %d" e m h) (e > m && m > h) );
    ( "Expert puzzles need more than the simple rules" >:: fun _ ->
      for _ = 1 to 10 do
        match rated (Puzzles.generate ~level:Expert ()) with
        | AlternateSolver.Hard | AlternateSolver.Expert -> ()
        | _ -> assert_failure "expert puzzle was rated Easy or Medium"
      done );
    ( "default level is Hard (9x9)" >:: fun _ ->
      let s = Puzzles.generate () in
      assert_equal Puzzles.Hard (Puzzles.level s);
      assert_equal 9 (Puzzles.size s) );
    ( "level_of_string ignores case and rejects unknown names" >:: fun _ ->
      assert_equal (Some Puzzles.Beginner) (Puzzles.level_of_string "BeGiNnEr");
      assert_equal None (Puzzles.level_of_string "impossible") );
  ]

(* A 6x6 puzzle with boxes 2 rows by 3 columns, and its only solution. *)
let six_solution =
  [|
    [| 1; 2; 3; 4; 5; 6 |];
    [| 4; 5; 6; 1; 2; 3 |];
    [| 2; 3; 1; 5; 6; 4 |];
    [| 5; 6; 4; 2; 3; 1 |];
    [| 3; 1; 2; 6; 4; 5 |];
    [| 6; 4; 5; 3; 1; 2 |];
  |]

let solver_tests =
  [
    ( "box_dims: 2x2, 2x3, 3x3" >:: fun _ ->
      assert_equal [ (2, 2); (2, 3); (3, 3) ] (List.map Solver.box_dims [ 4; 6; 9 ]) );
    ( "6x6: solver fills a puzzle back to its answer" >:: fun _ ->
      assert_bool "hand-written answer is valid" (solution_ok 6 six_solution);
      let p = Array.map (Array.map Option.some) six_solution in
      List.iter (fun (r, c) -> p.(r).(c) <- None)
        [ (0, 0); (1, 4); (2, 2); (3, 5); (4, 1); (5, 3); (0, 5); (5, 0) ];
      assert_equal (Some six_solution) (Solver.solve p);
      assert_equal ~printer:string_of_int 1 (Solver.count_solutions p) );
    ( "6x6: a 2x3 box conflict is caught" >:: fun _ ->
      (* (0,0) and (1,2) share a 2x3 box but not a row or column. *)
      let p = Array.make_matrix 6 6 None in
      p.(0).(0) <- Some 1;
      p.(1).(2) <- Some 1;
      assert_equal ~printer:string_of_int 0 (Solver.count_solutions p) );
    ( "4x4 and 6x6 empty boards have many solutions" >:: fun _ ->
      assert_equal 2 (Solver.count_solutions (Array.make_matrix 4 4 None));
      assert_equal 2 (Solver.count_solutions (Array.make_matrix 6 6 None)) );
  ]

let game_tests =
  [
    ( "4x4 game: cursor clamps at 3 and digits above 4 are ignored" >:: fun _ ->
      let g = Game.create (Puzzles.generate ~level:Tiny ()) in
      assert_equal 4 (Game.size g);
      assert_equal (3, 3) (Game.cursor (Game.select g 99 99));
      (* Find an empty cell, then try typing 5 into it. *)
      let rec first_empty i =
        let r, c = (i / 4, i mod 4) in
        if Game.cell g r c = Game.Empty then (r, c) else first_empty (i + 1)
      in
      let r, c = first_empty 0 in
      let g = Game.select g r c in
      assert_equal Game.Empty (Game.cell (Game.enter g 5) r c) );
    ( "6x6 game: solving every cell completes it, using only logical hints" >:: fun _ ->
      let rec play g k =
        if Game.is_complete g then k
        else
          let g, reason = Game.hint g in
          assert_bool ("hint fell back to revealing: " ^ reason)
            (not (String.starts_with ~prefix:"No simple step" reason));
          play g (k + 1)
      in
      let s = Puzzles.generate ~level:Beginner () in
      let hints = play (Game.create s) 0 in
      assert_equal ~printer:string_of_int (36 - Puzzles.clue_count s) hints );
  ]

let () =
  run_test_tt_main
    ("levels"
    >::: List.concat_map level_tests Puzzles.levels
         @ generator_tests @ solver_tests @ game_tests)
