type puzzle = int option array array

(* Internally the solver works on an [int array array] where [0] means an
   empty cell, plus one bitmask per row, column, and box. Bit [d - 1] of a
   mask is set when digit [d] is already used in that row, column, or box,
   so "which digits could go here?" is a couple of bit operations. *)

let box_dims n =
  if n < 1 then invalid_arg "Solver.box_dims: size must be positive";
  (* The tallest box height that divides [n] without being taller than it
     is wide: 4 -> 2x2, 6 -> 2x3, 9 -> 3x3. *)
  let rec find h = if h * h <= n && n mod h = 0 then h else find (h - 1) in
  let h = find (int_of_float (sqrt (float_of_int n))) in
  (h, n / h)

(* Specified in solver.mli. *)
let valid_shape (p : puzzle) =
  let n = Array.length p in
  n >= 1 && Array.for_all (fun row -> Array.length row = n) p

(** [popcount m] is the number of set bits in [m]. *)
let popcount m =
  let rec go m acc = if m = 0 then acc else go (m land (m - 1)) (acc + 1) in
  go m 0

(** [lowest_digit m] is the digit of the lowest set bit of [m]. Requires
    [m <> 0]. *)
let lowest_digit m =
  let rec go m d = if m land 1 = 1 then d else go (m lsr 1) (d + 1) in
  go m 1

(* Search state for one board. [bh] and [bw] are the height and width of a
   box. *)
type state = {
  n : int;
  bh : int;
  bw : int;
  grid : int array array;
  rows : int array;
  cols : int array;
  boxes : int array;
}

(** [box_index st r c] is the number of the box holding cell ([r], [c]).
    Boxes are numbered left to right, then top to bottom, and there are
    [n / bw] boxes across each band. On a 6x6 board, for example, cell
    (3, 4) is in box 3: band 1 (rows 2-3), right-hand box. *)
let box_index st r c = (r / st.bh * (st.n / st.bw)) + (c / st.bw)

(** [place st r c d] writes digit [d] into cell ([r], [c]) and marks [d]
    as used in that cell's row, column, and box. Requires: [d] is not
    already used there. *)
let place st r c d =
  let bit = 1 lsl (d - 1) in
  st.grid.(r).(c) <- d;
  st.rows.(r) <- st.rows.(r) lor bit;
  st.cols.(c) <- st.cols.(c) lor bit;
  let bx = box_index st r c in
  st.boxes.(bx) <- st.boxes.(bx) lor bit

(** [unplace st r c d] undoes [place st r c d]: it empties the cell and
    marks [d] as free again in its row, column, and box. *)
let unplace st r c d =
  let mask = lnot (1 lsl (d - 1)) in
  st.grid.(r).(c) <- 0;
  st.rows.(r) <- st.rows.(r) land mask;
  st.cols.(c) <- st.cols.(c) land mask;
  let bx = box_index st r c in
  st.boxes.(bx) <- st.boxes.(bx) land mask

(** [init p] is [Some st] for the givens of [p], or [None] if a given is out
    of range or two givens in the same row, column, or box share a digit.
    Without this check the search would happily "solve" a puzzle whose
    clues already conflict. *)
let init (p : puzzle) =
  let n = Array.length p in
  let bh, bw = box_dims n in
  let st =
    {
      n;
      bh;
      bw;
      grid = Array.make_matrix n n 0;
      rows = Array.make n 0;
      cols = Array.make n 0;
      boxes = Array.make n 0;
    }
  in
  let ok = ref true in
  for r = 0 to n - 1 do
    for c = 0 to n - 1 do
      match p.(r).(c) with
      | None -> ()
      | Some d ->
          if d < 1 || d > n then ok := false
          else
            let bit = 1 lsl (d - 1) in
            if
              st.rows.(r) land bit <> 0
              || st.cols.(c) land bit <> 0
              || st.boxes.(box_index st r c) land bit <> 0
            then ok := false
            else place st r c d
    done
  done;
  if !ok then Some st else None

(** [candidates st r c] is the bitmask of digits that could go in the empty
    cell ([r], [c]) right now. *)
let candidates st r c =
  let full = (1 lsl st.n) - 1 in
  full land lnot (st.rows.(r) lor st.cols.(c) lor st.boxes.(box_index st r c))

(** [best_cell st] picks the empty cell with the fewest candidates (the
    "most constrained" cell) and returns [Some (row, col, mask)], or [None]
    if the board has no empty cells. Trying the hardest cell first keeps the
    search small: a cell with one candidate is forced, and a cell with zero
    tells us immediately that this branch is a dead end. *)
let best_cell st =
  let best = ref None in
  let best_size = ref max_int in
  (try
     for r = 0 to st.n - 1 do
       for c = 0 to st.n - 1 do
         if st.grid.(r).(c) = 0 then begin
           let m = candidates st r c in
           let size = popcount m in
           if size < !best_size then begin
             best := Some (r, c, m);
             best_size := size;
             (* Can't do better than zero or one choice, so stop looking. *)
             if size <= 1 then raise Exit
           end
         end
       done
     done
   with Exit -> ());
  !best

(** [search st limit on_solution] runs a backtracking search, calling
    [on_solution st.grid] each time the board becomes full. It stops after
    finding [limit] solutions and returns how many it found. The board is
    restored to its starting state when [search] returns. *)
let search st limit on_solution =
  let found = ref 0 in
  let rec go () =
    if !found < limit then
      match best_cell st with
      | None ->
          incr found;
          on_solution st.grid
      | Some (r, c, m) ->
          let rest = ref m in
          while !rest <> 0 && !found < limit do
            let d = lowest_digit !rest in
            rest := !rest land (!rest - 1);
            place st r c d;
            go ();
            unplace st r c d
          done
  in
  go ();
  !found

let solve (p : puzzle) : int array array option =
  match init p with
  | None -> None
  | Some st ->
      let answer = ref None in
      let save g = answer := Some (Array.map Array.copy g) in
      ignore (search st 1 save);
      !answer

let count_solutions (p : puzzle) : int =
  match init p with None -> 0 | Some st -> search st 2 (fun _ -> ())
