(** Type t represents a sudoku puzzle and its solution. Boards are n-by-n,
    where n depends on the level: 4 for [Tiny], 6 for [Beginner], and 9 for
    every other level. Rows and columns are numbered from 0, and digits run
    from 1 to n. *)
type t

(** How hard a generated puzzle is, from easiest to hardest:
    - [Tiny]: 4x4 board (2x2 boxes) with 6 clues.
    - [Beginner]: 6x6 board (boxes 2 rows by 3 columns) with 14 clues.
    - [Easy]: 9x9 with 40 clues.
    - [Medium]: 9x9 with 32 clues.
    - [Hard]: 9x9 with as few clues as possible.
    - [Expert]: like [Hard], but the grader in [AlternateSolver] must also
      rate it Hard or Expert, so simple rules are not enough to finish it. *)
type level = Tiny | Beginner | Easy | Medium | Hard | Expert

(** Every level, from easiest to hardest. *)
val levels : level list

(** [level_name l] is the display name of [l], such as ["Medium"]. *)
val level_name : level -> string

(** [level_of_string s] is the level whose name is [s], ignoring case, or
    [None] if there is no such level. *)
val level_of_string : string -> level option

(** [size_of_level l] is the side length of the board for level [l]. *)
val size_of_level : level -> int

(** [clue_target l] is the number of clues the generator stops at for
    level [l], or [0] if it removes every clue it can. *)
val clue_target : level -> int

(** [generate ?level ()] generates a new puzzle with exactly one solution at
    [level] (default [Hard]). *)
val generate : ?level:level -> unit -> t

(** [level s] is the level [s] was generated at. *)
val level : t -> level

(** [size s] is the side length of [s]'s board (4, 6, or 9). *)
val size : t -> int

(** [clue_count s] is the number of filled cells in [s]'s puzzle. *)
val clue_count : t -> int

(** Returns the current unsolved puzzle as a list of lists of integers *)
val get_puzzle : t -> int option list list

(** Checks if a user input sudoku puzzle is valid
    input is number, row, column*)
val validate : int -> int -> int -> t -> bool

(**alters the puzzle in place and returns the puzzle
    input is number, row, column*)
val set : int -> int -> int -> t -> t

(** Returns the solution of the sudoku puzzle as a list of lists of integers *)
val get_solution : t -> int list list

val is_solved : t -> bool

(** Checks if the representation of the sudoku puzzle is valid *)
val rep_ok : t -> bool
