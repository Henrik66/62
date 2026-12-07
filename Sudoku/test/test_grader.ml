open OUnit2
open Sudoku

(* Tests for [AlternateSolver.grade_puzzle]. Expected ratings come from the
   specification in alternateSolver.mli, or, for the Easy/Medium boundary,
   from the scoring rule in alternateSolver.ml: each naked single costs 1
   point and a total of at most 45 is Easy. Whether a puzzle can be finished
   by naked singles alone is checked by [naked_singles_finish] below, which
   is written from the Sudoku rules and does not use the grader. Hints
   ([next_step]) are tested in test_game.ml and test_levels.ml. *)

(* ---------- Helpers ---------- *)

(** [parse s] is the 9x9 puzzle written in [s] row by row, with ['.'] for an
    empty cell. Spaces are ignored. Requires: [s] has 81 other characters, each
    ['.'] or a digit 1 through 9. *)
let parse (s : string) : Solver.puzzle =
  let chars =
    String.to_seq s |> Seq.filter (fun c -> c <> ' ') |> Array.of_seq
  in
  Array.init 9 (fun r ->
      Array.init 9 (fun c ->
          match chars.((r * 9) + c) with
          | '.' -> None
          | d -> Some (Char.code d - Char.code '0')))

(** [blank cells p] is a copy of [p] with every ([row], [col]) in [cells]
    emptied. *)
let blank (cells : (int * int) list) (p : Solver.puzzle) : Solver.puzzle =
  let copy = Array.map Array.copy p in
  List.iter (fun (r, c) -> copy.(r).(c) <- None) cells;
  copy

(** [filled g] is the puzzle whose cells are all given by the grid [g]. *)
let filled (g : int array array) : Solver.puzzle =
  Array.map (Array.map Option.some) g

(** [count_blanks p] is the number of empty cells in [p]. *)
let count_blanks (p : Solver.puzzle) : int =
  Array.fold_left
    (Array.fold_left (fun n cell -> if cell = None then n + 1 else n))
    0 p

(** [naked_singles_finish p] is [true] if repeatedly filling an empty cell of
    the 9x9 puzzle [p] that has exactly one possible digit eventually fills
    every cell. It does not modify [p]. *)
let naked_singles_finish (p : Solver.puzzle) : bool =
  let b = Array.map Array.copy p in
  let possible r c =
    List.filter
      (fun d ->
        not
          (List.exists
             (fun i ->
               b.(r).(i) = Some d
               || b.(i).(c) = Some d
               || b.((r / 3 * 3) + (i / 3)).((c / 3 * 3) + (i mod 3)) = Some d)
             (List.init 9 Fun.id)))
      (List.init 9 succ)
  in
  let rec fill () =
    let single =
      List.find_map
        (fun i ->
          let r, c = (i / 9, i mod 9) in
          match (b.(r).(c), possible r c) with
          | None, [ d ] -> Some (r, c, d)
          | _ -> None)
        (List.init 81 Fun.id)
    in
    match single with
    | Some (r, c, d) ->
        b.(r).(c) <- Some d;
        fill ()
    | None -> count_blanks b = 0
  in
  fill ()

(** [printer d] is the constructor name of [d], for failure messages. *)
let printer : AlternateSolver.difficulty -> string = function
  | Easy -> "Easy"
  | Medium -> "Medium"
  | Hard -> "Hard"
  | Expert -> "Expert"
  | Invalid -> "Invalid"

(** [rated name expected p] is a test that [grade_puzzle p] is [expected]. *)
let rated name expected p =
  name >:: fun _ ->
  assert_equal ~printer expected (AlternateSolver.grade_puzzle p)

(* ---------- Puzzles ---------- *)

(* Wikipedia's example solution. *)
let wiki =
  parse
    "534678912 672195348 198342567 859761423 426853791 713924856 961537284 \
     287419635 345286179"

(* 46 cells of [wiki] emptied so that naked singles alone finish it. The
   text is kept so a test can parse a copy no other test has touched. *)
let singles_46_text =
  "...6..9.. 6.2..5.48 19.34..6. 8597....3 ..6.5...1 ..3....5. ....3..84 \
   .87..9635 34.2..1.."

let singles_46 = parse singles_46_text

(* [singles_46] with its top-left cell given back. Adding a clue keeps the
   puzzle finishable by naked singles. *)
let singles_45 =
  let p = Array.map Array.copy singles_46 in
  p.(0).(0) <- wiki.(0).(0);
  p

(* Arto Inkala's 2012 puzzle. It has one solution but needs techniques
   beyond singles and pairs, so the grader's rules stall on it. *)
let inkala =
  parse
    "8........ ..36..... .7..9.2.. .5...7... ....457.. ...1...3. ..1....68 \
     ..85...1. .9....4.."

(* Hand-checked solutions with 2x2 and 2x3 boxes. *)
let four =
  [| [| 1; 2; 3; 4 |]; [| 3; 4; 1; 2 |]; [| 2; 1; 4; 3 |]; [| 4; 3; 2; 1 |] |]

let six =
  [|
    [| 1; 2; 3; 4; 5; 6 |];
    [| 4; 5; 6; 1; 2; 3 |];
    [| 2; 3; 1; 5; 6; 4 |];
    [| 5; 6; 4; 2; 3; 1 |];
    [| 3; 1; 2; 6; 4; 5 |];
    [| 6; 4; 5; 3; 1; 2 |];
  |]

(** [diagonal n] is the cells on the main diagonal of an n-by-n board. Each is
    the only blank in its row, so a puzzle with these blanked is unique and
    finishable by naked singles. *)
let diagonal n = List.init n (fun i -> (i, i))

(* ---------- Suite ---------- *)

let suite =
  "grade_puzzle"
  >::: [
         rated "solved grid is Easy" Easy wiki;
         ( "45 naked singles is Easy (boundary)" >:: fun _ ->
           assert_equal ~printer:string_of_int 45 (count_blanks singles_45);
           assert_bool "needs more than naked singles"
             (naked_singles_finish singles_45);
           assert_equal ~printer Easy (AlternateSolver.grade_puzzle singles_45)
         );
         ( "46 naked singles is Medium (boundary)" >:: fun _ ->
           assert_equal ~printer:string_of_int 46 (count_blanks singles_46);
           assert_bool "needs more than naked singles"
             (naked_singles_finish singles_46);
           assert_equal ~printer Medium
             (AlternateSolver.grade_puzzle singles_46) );
         rated "unique puzzle the rules cannot finish is Expert" Expert inkala;
         rated "4x4 board is graded" Easy (blank (diagonal 4) (filled four));
         rated "6x6 board is graded" Easy (blank (diagonal 6) (filled six));
         (* These four cells hold 1 3 / 3 1, and 3 1 / 1 3 also works. *)
         rated "two solutions is Invalid" Invalid
           (blank [ (3, 5); (3, 8); (4, 5); (4, 8) ] wiki);
         (* No two givens clash, but (0, 8) must be 9 to finish row 0, and
            row 1 already has a 9 in column 8. *)
         rated "no solution is Invalid" Invalid
           (parse ("12345678. ........9" ^ String.make 63 '.'));
         ( "digits outside 1..9 are Invalid" >:: fun _ ->
           List.iter
             (fun d ->
               let p = Array.map Array.copy wiki in
               p.(0).(0) <- Some d;
               assert_equal ~printer ~msg:(string_of_int d) Invalid
                 (AlternateSolver.grade_puzzle p))
             [ 0; 10 ] );
         ( "malformed boards are Invalid, not an exception" >:: fun _ ->
           let ragged = Array.map Array.copy wiki in
           ragged.(8) <- Array.sub ragged.(8) 0 8;
           assert_equal ~printer Invalid (AlternateSolver.grade_puzzle [||]);
           assert_equal ~printer Invalid (AlternateSolver.grade_puzzle ragged)
         );
         ( "grading does not modify the puzzle" >:: fun _ ->
           let p = parse singles_46_text in
           ignore (AlternateSolver.grade_puzzle p);
           assert_equal (parse singles_46_text) p );
       ]

let () = run_test_tt_main suite
