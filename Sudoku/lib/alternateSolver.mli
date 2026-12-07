
(** Difficulty assigned to a Sudoku puzzle by [grade_puzzle]. [Invalid]
    indicates that the board is malformed or does not have exactly one
    solution. *)
type difficulty = Easy | Medium | Hard | Expert | Invalid


(** [grade_puzzle puzzle] assigns a difficulty using a sequence of logical
    Sudoku-solving techniques. It works on 4x4, 6x6, and 9x9 boards, but
    its score thresholds are tuned for 9x9. A malformed puzzle, or one with zero or more
    than one solution, is classified as [Invalid]. If the logical techniques
    cannot finish a valid unique puzzle, it is classified as [Expert]. *)
val grade_puzzle : Solver.puzzle -> difficulty

(** One cell a player can fill in next, found by logic alone. [reason]
    explains in plain words why [digit] goes at ([row], [col]). Rows and
    columns are numbered from 0. *)
type step = { row : int; col : int; digit : int; reason : string }

(** [next_step puzzle] is [Some s] if a naked single (a cell with only one
    possible digit) or a hidden single (a digit with only one possible cell
    in some row, column, or box) exists in [puzzle], preferring naked
    singles. It is [None] if neither rule applies or [puzzle] is not a
    square board of side at most 9 (4x4, 6x6, and 9x9 are supported).
    If [puzzle] has exactly one solution, [s.digit] is the solution's digit
    at ([s.row], [s.col]). It does not modify [puzzle]. *)
val next_step : Solver.puzzle -> step option
