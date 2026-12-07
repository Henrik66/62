(* Solving rules used by the grader. Their weights contribute to the
   difficulty score; [Backtrack] marks a puzzle the logical rules cannot
   finish. *)
type technique =
  | NakedSingle
  | HiddenSingle
  | PointingPair
  | NakedPair
  | Backtrack

(* Higher weights represent techniques treated as more difficult. *)
let weight_of = function
  | NakedSingle -> 1
  | HiddenSingle -> 3
  | PointingPair -> 10
  | NakedPair -> 15
  | Backtrack -> 50

type difficulty = Easy | Medium | Hard | Expert | Invalid

type grade_report = {
  difficulty : difficulty;
  total_score : int;
  steps_by_tech : (technique * int) list;
}

let classify_score score =
  if score <= 45 then Easy
  else if score <= 110 then Medium
  else if score <= 250 then Hard
  else Expert

(* Candidate digits 1 through n are stored in the low n bits of an int. *)
module BitSet = struct
  let empty = 0
  let full n = (1 lsl n) - 1
  let singleton digit = 1 lsl (digit - 1)
  let remove digit set = set land lnot (singleton digit)
  let mem digit set = set land singleton digit <> 0

  let count set =
    let rec loop remaining total =
      if remaining = 0 then total
      else loop (remaining land (remaining - 1)) (total + 1)
    in
    loop set 0

  let to_digit set =
    if set <= 0 || set land (set - 1) <> 0 then None
    else
      let rec find mask digit =
        if mask = 1 then Some digit else find (mask lsr 1) (digit + 1)
      in
      find set 1
end

(* Mutable working copy of a puzzle and the remaining candidates per cell. *)
type state = {
  n : int;
  values : int option array array;
  candidates : int array array;
}

(* Boards are n-by-n with boxes of shape [Solver.box_dims n]: 4x4, 6x6,
   and 9x9 in this game. Bigger boards would not fit the hint wording. *)
let board_shape_is_valid (puzzle : Solver.puzzle) =
  Solver.valid_shape puzzle && Array.length puzzle <= 9

(** [box_origin n row col] is the top-left cell of the box holding
    ([row], [col]) on an n-by-n board. *)
let box_origin n row col =
  let h, w = Solver.box_dims n in
  (row / h * h, col / w * w)

let initial_candidates values =
  let n = Array.length values in
  let h, w = Solver.box_dims n in
  Array.init n (fun row ->
      Array.init n (fun col ->
          match values.(row).(col) with
          | Some _ -> BitSet.empty
          | None ->
              let mask = ref (BitSet.full n) in
              let remove_if_filled = function
                | Some digit when digit >= 1 && digit <= n ->
                    mask := BitSet.remove digit !mask
                | _ -> ()
              in
              for index = 0 to n - 1 do
                remove_if_filled values.(row).(index);
                remove_if_filled values.(index).(col)
              done;
              let box_row, box_col = box_origin n row col in
              for r = box_row to box_row + h - 1 do
                for c = box_col to box_col + w - 1 do
                  remove_if_filled values.(r).(c)
                done
              done;
              !mask))

(* A "unit" is a list of the cells in one row, one column, or one box: a
   group that must hold every digit exactly once. These functions build
   the units of an n-by-n board. *)

(** [row_units n] is the n rows of an n-by-n board, top to bottom. *)
let row_units n =
  List.init n (fun row -> List.init n (fun col -> (row, col)))

(** [column_units n] is the n columns, left to right. *)
let column_units n =
  List.init n (fun col -> List.init n (fun row -> (row, col)))

(** [box_units n] is the n boxes, numbered left to right, then top to
    bottom. Box shape comes from [Solver.box_dims n]. *)
let box_units n =
  let h, w = Solver.box_dims n in
  List.init n (fun box ->
      let box_row = box / (n / w) * h and box_col = box mod (n / w) * w in
      List.init n (fun index ->
          (box_row + index / w, box_col + index mod w)))

(** [units n] is every row, then every column, then every box. *)
let units n = row_units n @ column_units n @ box_units n

let eliminate_candidate state row col digit =
  if state.values.(row).(col) <> None
     || not (BitSet.mem digit state.candidates.(row).(col))
  then false
  else begin
    state.candidates.(row).(col) <-
      BitSet.remove digit state.candidates.(row).(col);
    true
  end

let place_digit state row col digit =
  if state.values.(row).(col) <> None
     || not (BitSet.mem digit state.candidates.(row).(col))
  then false
  else begin
    state.values.(row).(col) <- Some digit;
    state.candidates.(row).(col) <- BitSet.empty;
    let n = state.n in
    let h, w = Solver.box_dims n in
    for index = 0 to n - 1 do
      ignore (eliminate_candidate state row index digit);
      ignore (eliminate_candidate state index col digit)
    done;
    let box_row, box_col = box_origin n row col in
    for r = box_row to box_row + h - 1 do
      for c = box_col to box_col + w - 1 do
        ignore (eliminate_candidate state r c digit)
      done
    done;
    true
  end

(* Each rule makes at most one placement or candidate elimination per call;
   the grading loop then restarts at the easiest rule. *)
let apply_one_naked_single state =
  let deduction = ref None in
  for row = 0 to state.n - 1 do
    for col = 0 to state.n - 1 do
      if !deduction = None
         && state.values.(row).(col) = None
         && BitSet.count state.candidates.(row).(col) = 1
      then
        match BitSet.to_digit state.candidates.(row).(col) with
        | Some digit -> deduction := Some (row, col, digit)
        | None -> ()
    done
  done;
  match !deduction with
  | None -> false
  | Some (row, col, digit) -> place_digit state row col digit

let apply_one_hidden_single state =
  let deduction = ref None in
  List.iter
    (fun unit ->
      for digit = 1 to state.n do
        if !deduction = None then begin
          let possible_cells =
            List.filter
              (fun (row, col) ->
                state.values.(row).(col) = None
                && BitSet.mem digit state.candidates.(row).(col))
              unit
          in
          match possible_cells with
          | [ (row, col) ] -> deduction := Some (row, col, digit)
          | _ -> ()
        end
      done)
    (units state.n);
  match !deduction with
  | None -> false
  | Some (row, col, digit) -> place_digit state row col digit

let apply_one_pointing_pair state =
  let changed = ref false in
  List.iteri
    (fun box_index box ->
      for digit = 1 to state.n do
        if not !changed then begin
          let possible_cells =
            List.filter
              (fun (row, col) ->
                state.values.(row).(col) = None
                && BitSet.mem digit state.candidates.(row).(col))
              box
          in
          match possible_cells with
          | [ (row1, col1); (row2, col2) ] ->
              let h, w = Solver.box_dims state.n in
              let box_row = box_index / (state.n / w) * h
              and box_col = box_index mod (state.n / w) * w in
              if row1 = row2 then
                for col = 0 to state.n - 1 do
                  if col < box_col || col >= box_col + w then
                    changed :=
                      eliminate_candidate state row1 col digit || !changed
                done
              else if col1 = col2 then
                for row = 0 to state.n - 1 do
                  if row < box_row || row >= box_row + h then
                    changed :=
                      eliminate_candidate state row col1 digit || !changed
                done
          | _ -> ()
        end
      done)
    (box_units state.n);
  !changed

let apply_one_naked_pair state =
  let changed = ref false in
  List.iter
    (fun unit ->
      let two_candidate_cells =
        List.filter
          (fun (row, col) ->
            state.values.(row).(col) = None
            && BitSet.count state.candidates.(row).(col) = 2)
          unit
      in
      List.iter
        (fun (pair_row, pair_col) ->
          if not !changed then begin
            let pair_mask = state.candidates.(pair_row).(pair_col) in
            let matching_cells =
              List.filter
                (fun (row, col) ->
                  state.candidates.(row).(col) = pair_mask)
                two_candidate_cells
            in
            match matching_cells with
            | [ first; second ] ->
                List.iter
                  (fun (row, col) ->
                    if not !changed
                       && (row, col) <> first
                       && (row, col) <> second
                    then
                      for digit = 1 to state.n do
                        if BitSet.mem digit pair_mask then
                          changed :=
                            eliminate_candidate state row col digit || !changed
                      done)
                  unit
            | _ -> ()
          end)
        two_candidate_cells)
    (units state.n);
  !changed

let has_contradiction state =
  let empty_cell_has_no_candidates =
    let found = ref false in
    for row = 0 to state.n - 1 do
      for col = 0 to state.n - 1 do
        if state.values.(row).(col) = None
           && state.candidates.(row).(col) = BitSet.empty
        then found := true
      done
    done;
    !found
  in
  let unit_has_unplaceable_digit =
    List.exists
      (fun unit ->
        List.exists
          (fun digit ->
            let already_placed =
              List.exists
                (fun (row, col) -> state.values.(row).(col) = Some digit)
                unit
            in
            not already_placed
            && not
                 (List.exists
                    (fun (row, col) ->
                      state.values.(row).(col) = None
                      && BitSet.mem digit state.candidates.(row).(col))
                    unit))
          (List.init state.n (fun index -> index + 1)))
      (units state.n)
  in
  empty_cell_has_no_candidates || unit_has_unplaceable_digit

let is_solved state =
  Array.for_all
    (Array.for_all (function Some _ -> true | None -> false))
    state.values

let increment_technique technique history =
  let rec update = function
    | [] -> [ (technique, 1) ]
    | (existing, count) :: rest when existing = technique ->
        (existing, count + 1) :: rest
    | entry :: rest -> entry :: update rest
  in
  update history

(* Grade only well-shaped puzzles with exactly one solution. Logical rules are
   applied in increasing weight order until solved or until they stall. *)
let grade_puzzle (puzzle : Solver.puzzle) =
  let invalid_report =
    { difficulty = Invalid; total_score = 0; steps_by_tech = [] }
  in
  if not (board_shape_is_valid puzzle) || Solver.count_solutions puzzle <> 1
  then invalid_report.difficulty
  else
    let values = Array.map Array.copy puzzle in
    let state =
      { n = Array.length values; values; candidates = initial_candidates values }
    in
    let rules =
      [
        (NakedSingle, apply_one_naked_single);
        (HiddenSingle, apply_one_hidden_single);
        (PointingPair, apply_one_pointing_pair);
        (NakedPair, apply_one_naked_pair);
      ]
    in
    let rec loop score history =
      if has_contradiction state then invalid_report
      else if is_solved state then
        {
          difficulty = classify_score score;
          total_score = score;
          steps_by_tech = history;
        }
      else
        let rec try_rules = function
          | [] -> None
          | (technique, apply) :: rest ->
              if apply state then Some technique else try_rules rest
        in
        match try_rules rules with
        | Some technique ->
            loop
              (score + weight_of technique)
              (increment_technique technique history)
        | None ->
            {
              difficulty = Expert;
              total_score = score + weight_of Backtrack;
              steps_by_tech = increment_technique Backtrack history;
            }
    in
    let grade_report = loop 0 [] in
    grade_report.difficulty 



(* ---------- Hints ---------- *)

type step = { row : int; col : int; digit : int; reason : string }

(* [units n] lists the n rows, then the n columns, then the n boxes. *)
let unit_name n index =
  if index < n then "row" else if index < 2 * n then "column" else "box"

let naked_single puzzle candidates =
  List.find_map
    (fun (row, col) ->
      if puzzle.(row).(col) <> None then None
      else
        match BitSet.to_digit candidates.(row).(col) with
        | Some digit ->
            Some
              {
                row;
                col;
                digit;
                reason =
                  Printf.sprintf
                    "%d is the only digit not already in this cell's row, \
                     column, or box."
                    digit;
              }
        | None -> None)
    (List.concat (row_units (Array.length puzzle)))

let hidden_single puzzle candidates =
  List.find_map
    (fun (index, unit) ->
      List.find_map
        (fun digit ->
          match
            List.filter
              (fun (row, col) ->
                puzzle.(row).(col) = None
                && BitSet.mem digit candidates.(row).(col))
              unit
          with
          | [ (row, col) ] ->
              Some
                {
                  row;
                  col;
                  digit;
                  reason =
                    Printf.sprintf "This is the only cell in its %s where %d can go."
                      (unit_name (Array.length puzzle) index) digit;
                }
          | _ -> None)
        (List.init (Array.length puzzle) (fun i -> i + 1)))
    (List.mapi (fun i unit -> (i, unit)) (units (Array.length puzzle)))

let next_step (puzzle : Solver.puzzle) =
  if not (board_shape_is_valid puzzle) then None
  else
    let candidates = initial_candidates puzzle in
    match naked_single puzzle candidates with
    | Some step -> Some step
    | None -> hidden_single puzzle candidates
