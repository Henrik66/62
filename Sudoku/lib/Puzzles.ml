(* Representation of sudoku puzzles and generators *)
let () = Random.self_init ()

type level = Tiny | Beginner | Easy | Medium | Hard | Expert

(* The public values below are specified in Puzzles.mli. *)

let levels = [ Tiny; Beginner; Easy; Medium; Hard; Expert ]

let level_name = function
  | Tiny -> "Tiny"
  | Beginner -> "Beginner"
  | Easy -> "Easy"
  | Medium -> "Medium"
  | Hard -> "Hard"
  | Expert -> "Expert"

let level_of_string s =
  List.find_opt
    (fun l -> String.lowercase_ascii (level_name l) = String.lowercase_ascii s)
    levels

let size_of_level = function
  | Tiny -> 4
  | Beginner -> 6
  | Easy | Medium | Hard | Expert -> 9

(* How many clues each level keeps. The generator stops removing clues once
   it is down to this many, so a bigger number means more information and
   an easier puzzle. [0] means "remove every clue you can while the puzzle
   still has exactly one solution". *)
let clue_target = function
  | Tiny -> 6
  | Beginner -> 14
  | Easy -> 40
  | Medium -> 32
  | Hard | Expert -> 0

type t = {
  puzzle : int option array array;
  solution : int array array;
  level : level;
}

(* AF: [{ puzzle; solution; level }] is a puzzle at difficulty [level]
   whose clues are the [Some] cells of [puzzle] and whose answer key is
   [solution].
   RI: Let n = [size_of_level level] and (h, w) = [Solver.box_dims n].
   [puzzle] and [solution] are n-by-n. Every row, every column, and every
   h-by-w box of [solution] holds 1 through n exactly once. Every [Some d]
   in [puzzle] equals the [solution] digit in that cell. *)

(** [rep_ok sudoku] checks the representation invariant above. *)
let rep_ok (sudoku : t) : bool =
  let n = size_of_level sudoku.level in
  let h, w = Solver.box_dims n in
  let square a =
    Array.length a = n && Array.for_all (fun r -> Array.length r = n) a
  in
  if not (square sudoku.solution && square sudoku.puzzle) then false
  else
    let valid_group nums =
      let seen = Array.make (n + 1) false in
      Array.for_all
        (fun d ->
          d >= 1 && d <= n
          && if seen.(d) then false else (seen.(d) <- true; true))
        nums
    in
    let idx = Array.init n Fun.id in
    let col i = Array.map (fun r -> sudoku.solution.(r).(i)) idx in
    (* Box [i] counts left to right, then top to bottom; there are
       [n / w] boxes in each band. *)
    let box i =
      let r0 = i / (n / w) * h and c0 = i mod (n / w) * w in
      Array.map (fun k -> sudoku.solution.(r0 + (k / w)).(c0 + (k mod w))) idx
    in
    let clues_valid =
      Array.for_all
        (fun r ->
          Array.for_all
            (fun c ->
              match sudoku.puzzle.(r).(c) with
              | None -> true
              | Some d -> d = sudoku.solution.(r).(c))
            idx)
        idx
    in
    Array.for_all
      (fun i ->
        valid_group sudoku.solution.(i) && valid_group (col i)
        && valid_group (box i))
      idx
    && clues_valid

(** [shuffle a] shuffles array [a] in place (Fisher-Yates). *)
let shuffle a =
  for i = Array.length a - 1 downto 1 do
    let j = Random.int (i + 1) in
    let tmp = a.(i) in
    a.(i) <- a.(j);
    a.(j) <- tmp
  done

(** [is_valid grid row col num] is [true] if [num] can be placed at
    ([row], [col]) without repeating a value in that row, column, or box.
    [grid] uses [0] to represent an empty cell. *)
let is_valid grid row col num =
  let n = Array.length grid in
  let h, w = Solver.box_dims n in
  let box_row = row / h * h and box_col = col / w * w in
  let rec check i =
    if i = n then true
    else if
      grid.(row).(i) = num
      || grid.(i).(col) = num
      || grid.(box_row + (i / w)).(box_col + (i mod w)) = num
    then false
    else check (i + 1)
  in
  check 0

(** [fill_grid grid row col] fills [grid] with a valid completed Sudoku,
    starting at ([row], [col]), trying digits in a random order. It returns
    [true] when the grid is filled and [false] if the current choices cannot
    produce a solution. The grid is updated in place. *)
let rec fill_grid grid row col =
  let n = Array.length grid in
  if row = n then true
  else
    let next_row, next_col =
      if col = n - 1 then (row + 1, 0) else (row, col + 1)
    in
    let candidates = Array.init n (fun i -> i + 1) in
    shuffle candidates;
    Array.exists
      (fun d ->
        is_valid grid row col d
        && begin
             grid.(row).(col) <- d;
             fill_grid grid next_row next_col
             || begin
                  grid.(row).(col) <- 0;
                  false
                end
           end)
      candidates

(** [remove_clues solution target] is a puzzle made from [solution] by
    trying to empty each cell once, in a random order. A cell stays empty
    only when the puzzle still has exactly one solution, and removal stops
    once only [target] clues are left. *)
let remove_clues solution target =
  let n = Array.length solution in
  let puzzle = Array.map (Array.map (fun d -> Some d)) solution in
  let cells = Array.init (n * n) Fun.id in
  shuffle cells;
  let clues = ref (n * n) in
  Array.iter
    (fun cell ->
      if !clues > target then begin
        let r = cell / n and c = cell mod n in
        let saved = puzzle.(r).(c) in
        puzzle.(r).(c) <- None;
        if Solver.count_solutions puzzle = 1 then decr clues
        else puzzle.(r).(c) <- saved
      end)
    cells;
  puzzle

(** [make level] is one freshly generated puzzle at [level]. *)
let make level =
  let n = size_of_level level in
  let solution = Array.make_matrix n n 0 in
  ignore (fill_grid solution 0 0);
  { puzzle = remove_clues solution (clue_target level); solution; level }

(** [needs_advanced p] is [true] if the grader rates [p] Hard or Expert,
    meaning the simplest solving rules are not enough to finish it. *)
let needs_advanced p =
  match AlternateSolver.grade_puzzle p.puzzle with
  | Hard | Expert -> true
  | Easy | Medium | Invalid -> false

(* How many puzzles [generate ~level:Expert] tries before settling for its
   last attempt. Each try takes a few milliseconds. *)
let expert_attempts = 50

(** [generate ?level ()] makes a puzzle at [level] (default [Hard]). An
    [Expert] puzzle is a [Hard] one (fewest clues) that the grader also
    rates Hard or Expert; generation retries until it finds one, up to
    [expert_attempts] times. *)
let generate ?(level = Hard) () : t =
  match level with
  | Expert ->
      let rec attempt k =
        let p = make Expert in
        if k <= 1 || needs_advanced p then p else attempt (k - 1)
      in
      attempt expert_attempts
  | _ -> make level

let level (sudoku : t) = sudoku.level
let size (sudoku : t) = Array.length sudoku.solution

let clue_count (sudoku : t) =
  Array.fold_left
    (fun acc row ->
      Array.fold_left
        (fun acc cell -> if cell = None then acc else acc + 1)
        acc row)
    0 sudoku.puzzle

(** [get_puzzle sudoku] returns the puzzle as a list of rows. Empty cells are
    represented by [None], and clue values by [Some n]. *)
let get_puzzle (sudoku : t) : int option list list =
  Array.to_list (Array.map Array.to_list sudoku.puzzle)

(** [get_solution sudoku] returns the completed solution as a list of rows. *)
let get_solution (sudoku : t) : int list list =
  Array.to_list (Array.map Array.to_list sudoku.solution)

let validate num row col (sudoku : t) = sudoku.solution.(row).(col) = num

let set num row col (sudoku : t) =
  sudoku.puzzle.(row).(col) <- Some num;
  sudoku

let is_solved (sudoku : t) =
  Array.for_all (Array.for_all (fun cell -> cell <> None)) sudoku.puzzle
