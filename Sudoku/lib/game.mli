(** The state of one game as the player sees it: which cells were given,
    what the player has typed, and which cell is selected.

    Values of type [t] are immutable. Every function that "changes" a game
    returns a new one, so the UI can keep old states if it wants (for
    example, for an undo feature later). The board is n-by-n, where n is
    [size g] (4, 6, or 9). Rows and columns are numbered 0 through n-1,
    starting from the top-left cell. *)

type t

(** What a single cell shows. *)
type cell =
  | Given of int  (** A clue from the generated puzzle. Cannot be changed. *)
  | Correct of int  (** Typed by the player and matches the solution. *)
  | Wrong of int  (** Typed by the player and does not match the solution. *)
  | Empty  (** Not filled in yet. *)

(** [create p] is a new game for puzzle [p] with no player entries and the
    top-left cell selected. It reads [p] but does not modify it. *)
val create : Puzzles.t -> t

(** [size g] is the side length of [g]'s board. *)
val size : t -> int

(** [cell g row col] is what the cell at ([row], [col]) shows in [g].
    Requires: [row] and [col] are in 0..[size g - 1]. *)
val cell : t -> int -> int -> cell

(** [cursor g] is the ([row], [col]) of the selected cell. *)
val cursor : t -> int * int

(** [select g row col] is [g] with the cell at ([row], [col]) selected.
    Coordinates outside 0..[size g - 1] are clamped to the nearest edge. *)
val select : t -> int -> int -> t

(** [move g dr dc] is [g] with the selection moved by [dr] rows and [dc]
    columns, stopping at the edges of the grid. *)
val move : t -> int -> int -> t

(** [enter g n] is [g] with [n] typed into the selected cell. It is [g]
    unchanged if the selected cell is a given or [n] is not in
    1..[size g]. *)
val enter : t -> int -> t

(** [clear g] is [g] with the player's entry in the selected cell removed.
    It is [g] unchanged if the selected cell is a given. *)
val clear : t -> t

(** [wrong_count g] is the number of cells currently showing [Wrong]. *)
val wrong_count : t -> int

(** [mistakes g] is the cumulative number of incorrect entries made in [g].
    Correcting or clearing an entry does not reduce this count. *)
val mistakes : t -> int

(** [difficulty g] is the initial puzzle's graded difficulty. *)
val difficulty : t -> AlternateSolver.difficulty

(** [is_complete g] is [true] if every cell is [Given] or [Correct], that
    is, the player has solved the puzzle. *)
val is_complete : t -> bool

(** [hint g] is [(g', reason)], where [g'] is [g] with one more cell filled
    in correctly, that cell selected, and one more hint counted, and
    [reason] explains in plain words why that digit goes there. It uses
    logic when it can and otherwise reveals the selected cell (or the first
    unsolved cell if the selected one is already correct). If [g] is
    already complete, [g'] is [g] and no hint is counted. *)
val hint : t -> t * string

(** [hints_used g] is the number of hints used to reach [g]. *)
val hints_used : t -> int

(** [elapsed_seconds g] is the elapsed wall-clock time in seconds since
    [g] was created. *)
val elapsed_seconds : t -> float

(** [elapsed_whole_seconds g] is elapsed time, rounded down to whole
    seconds, since [g] was created. *)
val elapsed_whole_seconds : t -> int

(** [score g] is the score for [g] using its graded difficulty, elapsed
    whole seconds, and cumulative mistakes. It raises [Invalid_argument]
    if the puzzle has invalid difficulty. *)
val score : t -> int

(** [score_at_elapsed_seconds g seconds] is the score for [g] using [seconds]
    as elapsed whole seconds. It raises [Invalid_argument] if [seconds] is
    negative or the puzzle has invalid difficulty. *)
val score_at_elapsed_seconds : t -> int -> int
