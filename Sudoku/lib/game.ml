type cell =
  | Given of int
  | Correct of int
  | Wrong of int
  | Unchecked of int
  | Empty

(* AF: [{ sudoku; givens; entries; checked; cursor; ... }] is a game of
   [sudoku] where [givens.(r).(c) = Some n] means cell (r, c) is the clue
   [n], [entries.(r).(c) = Some n] means the player typed [n] there,
   [checked.(r).(c)] means that entry has been checked since it was typed,
   [cursor] is the selected (row, col), [hints] is how many hints the
   player has used, [mistakes] is how many wrong entries checks found,
   [difficulty] is the rating of the initial puzzle, [started_at] is
   the wall-clock time the game was created, and [finished_at] is
   [Some t] if the board is solved, where [t] is when it was solved.
   RI: Let n = [Puzzles.size sudoku]. [givens], [entries] and [checked] are
   n-by-n; no cell is [Some] in both [givens] and [entries]; every [Some d]
   has [d] in 1..n; [checked.(r).(c)] only where [entries.(r).(c)] is
   [Some]; both components of [cursor] are in 0..n-1; [hints >= 0] and
   [mistakes >= 0]; [finished_at <> None] exactly when every cell is a
   given or holds the correct digit.
   [entries] and [checked] are never mutated after a [t] is built, so
   values can share them. *)
type t = {
  sudoku : Puzzles.t;
  givens : int option array array;
  entries : int option array array;
  checked : bool array array;
  cursor : int * int;
  hints : int;
  mistakes : int;
  difficulty : AlternateSolver.difficulty;
  started_at : float;
  finished_at : float option;
}

(** [size g] is the side length of [g]'s board (4, 6, or 9). *)
let size g = Array.length g.givens

(** [clamp g i] is [i] moved into the range 0..[size g - 1], so the
    cursor can never leave the board. *)
let clamp g i = max 0 (min (size g - 1) i)

let create sudoku =
  let givens =
    Puzzles.get_puzzle sudoku
    |> List.map Array.of_list |> Array.of_list
  in
  let difficulty = AlternateSolver.grade_puzzle givens in
  {
    sudoku;
    givens;
    entries =
      Array.make_matrix (Puzzles.size sudoku) (Puzzles.size sudoku) None;
    checked =
      Array.make_matrix (Puzzles.size sudoku) (Puzzles.size sudoku) false;
    cursor = (0, 0);
    hints = 0;
    mistakes = 0;
    difficulty;
    started_at = Unix.gettimeofday ();
    finished_at = None;
  }

(** [truth g row col] is what the cell at ([row], [col]) would show if
    every entry were checked. *)
let truth g row col =
  match (g.givens.(row).(col), g.entries.(row).(col)) with
  | Some n, _ -> Given n
  | None, Some n ->
      if Puzzles.validate n row col g.sudoku then Correct n else Wrong n
  | None, None -> Empty

let cell g row col =
  match g.entries.(row).(col) with
  | Some n when not g.checked.(row).(col) -> Unchecked n
  | _ -> truth g row col

let cursor g = g.cursor
let select g row col = { g with cursor = (clamp g row, clamp g col) }

let move g dr dc =
  let r, c = g.cursor in
  select g (r + dr) (c + dc)

(** [solved g] is [true] if every cell of [g] is a given or holds the
    correct digit, checked or not. *)
let solved g =
  let n = size g in
  List.for_all
    (fun i ->
      match truth g (i / n) (i mod n) with
      | Given _ | Correct _ -> true
      | Wrong _ | Unchecked _ | Empty -> false)
    (List.init (n * n) Fun.id)

(** [set_entry ?checked g v] is [g] with the selected cell's entry
    replaced by [v] and marked as [checked] (default [false]), or [g]
    itself if that cell is a given. *)
let set_entry ?(checked = false) g v =
  let r, c = g.cursor in
  if g.givens.(r).(c) <> None then g
  else
    let entries = Array.map Array.copy g.entries in
    entries.(r).(c) <- v;
    let marks = Array.map Array.copy g.checked in
    marks.(r).(c) <- checked && v <> None;
    let g' = { g with entries; checked = marks } in
    let finished_at =
      if not (solved g') then None
      else
        match g.finished_at with
        | Some t -> Some t
        | None -> Some (Unix.gettimeofday ())
    in
    { g' with finished_at }

let enter g n =
  if n < 1 || n > size g then g
  else
    set_entry g (Some n)

let clear g = set_entry g None

(** [newly_wrong g] is the number of unchecked entries in [g] that are
    wrong, that is, the mistakes the next [check] will find. *)
let newly_wrong g =
  let total = ref 0 in
  for r = 0 to size g - 1 do
    for c = 0 to size g - 1 do
      match (cell g r c, truth g r c) with
      | Unchecked _, Wrong _ -> incr total
      | _ -> ()
    done
  done;
  !total

let check g =
  {
    g with
    checked = Array.map (Array.map Option.is_some) g.entries;
    mistakes = g.mistakes + newly_wrong g;
  }

(** [count view g p] is the number of cells (r, c) of [g] where
    [p (view g r c)]. *)
let count view g p =
  let total = ref 0 in
  for r = 0 to size g - 1 do
    for c = 0 to size g - 1 do
      if p (view g r c) then incr total
    done
  done;
  !total

let wrong_count g = count cell g (function Wrong _ -> true | _ -> false)

let unchecked_count g =
  count cell g (function Unchecked _ -> true | _ -> false)

let is_complete g = g.finished_at <> None

let hints_used g = g.hints
let mistakes g = g.mistakes
let difficulty g = g.difficulty
let elapsed_seconds g =
  Option.value g.finished_at ~default:(Unix.gettimeofday ()) -. g.started_at
let elapsed_whole_seconds g = max 0 (int_of_float (elapsed_seconds g))

let score_at_elapsed_seconds g elapsed_seconds =
  if elapsed_seconds < 0 then
    invalid_arg "Game.score_at_elapsed_seconds: elapsed seconds must be non-negative";
  let base_points, target_seconds, mistake_penalty =
    match g.difficulty with
    | AlternateSolver.Easy -> (100, 3 * 60, 15)
    | AlternateSolver.Medium -> (250, 6 * 60, 25)
    | AlternateSolver.Hard -> (500, 10 * 60, 40)
    | AlternateSolver.Expert -> (800, 15 * 60, 50)
    | AlternateSolver.Invalid ->
        invalid_arg "Game.score: cannot score a puzzle with invalid difficulty"
  in
  base_points
  + max 0 (target_seconds - elapsed_seconds)
  - (g.mistakes * mistake_penalty)

let score g = score_at_elapsed_seconds g (elapsed_whole_seconds g)

(** [known_board g] is the grid of givens and correct entries in [g], with
    every other cell empty. *)
let known_board g =
  Array.init (size g) (fun r ->
      Array.init (size g) (fun c ->
          match truth g r c with
          | Given n | Correct n -> Some n
          | Wrong _ | Unchecked _ | Empty -> None))

(** [reveal_target g] is the selected cell if it is not yet correct, or
    else the first such cell in reading order. Requires: [g] is not
    complete. *)
let reveal_target g =
  let open_cell (r, c) =
    match truth g r c with
    | Wrong _ | Unchecked _ | Empty -> true
    | Given _ | Correct _ -> false
  in
  if open_cell g.cursor then g.cursor
  else
    let n = size g in
    List.find open_cell (List.init (n * n) (fun i -> (i / n, i mod n)))

let hint g =
  if is_complete g then (g, "The puzzle is already solved.")
  else
    let row, col, digit, reason =
      match AlternateSolver.next_step (known_board g) with
      | Some s -> (s.row, s.col, s.digit, s.reason)
      | None ->
          let r, c = reveal_target g in
          let solution = Puzzles.get_solution g.sudoku in
          ( r,
            c,
            List.nth (List.nth solution r) c,
            "No simple step is left, so this cell's answer was revealed." )
    in
    let g = set_entry ~checked:true (select g row col) (Some digit) in
    ({ g with hints = g.hints + 1 }, reason)
