(** Backtracking Sudoku solver.

    A puzzle is an n-by-n grid of rows (n is 4, 6, or 9 in this game). The
    board is split into boxes whose shape is [box_dims n]: 2x2 on a 4x4
    board, 2 rows by 3 columns on a 6x6 board, and 3x3 on a 9x9 board.
    [Some d] is a filled cell holding [d] (1 through n), and [None] is an
    empty cell. No function in this module modifies the grid it is given. *)

type puzzle = int option array array

(** [box_dims n] is [(height, width)] of one box on an n-by-n board: the
    tallest height that divides [n] and is at most the width. For example
    [(2, 2)] for 4, [(2, 3)] for 6, and [(3, 3)] for 9.
    Raises: [Invalid_argument] if [n < 1]. *)
val box_dims : int -> int * int

(** [valid_shape p] is [true] if [p] has at least one row and is square. *)
val valid_shape : puzzle -> bool

(** [solve p] is [Some s], where [s] is a completed grid that fills in every
    empty cell of [p] and keeps every filled cell unchanged, or [None] if [p]
    has no solution. If [p] has more than one solution, [s] is one of them.
    Requires: [valid_shape p]. *)
val solve : puzzle -> int array array option

(** [count_solutions p] is the number of solutions of [p], capped at [2]. It
    is [0] if [p] has no solution (including when its filled cells already
    break a rule), [1] if it has exactly one, and [2] if it has two or more.
    Requires: [valid_shape p]. *)
val count_solutions : puzzle -> int
