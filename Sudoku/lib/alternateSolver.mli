
(** Difficulty assigned to a Sudoku puzzle by [grade_puzzle]. [Invalid]
    indicates that the board is malformed or does not have exactly one
    solution. *)
type difficulty = Easy | Medium | Hard | Expert | Invalid


(** [grade_puzzle puzzle] assigns a difficulty using a sequence of logical
    Sudoku-solving techniques. A malformed puzzle, or one with zero or more
    than one solution, is classified as [Invalid]. If the logical techniques
    cannot finish a valid unique puzzle, it is classified as [Expert]. *)
val grade_puzzle : Solver.puzzle -> difficulty
