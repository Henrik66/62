(** Persistent local leaderboard records for completed games. *)

type entry = {
  player_name : string;
  difficulty : AlternateSolver.difficulty;
  score : int;
  elapsed_seconds : int;
  mistakes : int;
}

(** Why a game submission was rejected. Storage errors are raised as
    filesystem exceptions. *)
type submission_error =
  | Incomplete_game
  | Empty_player_name
  | Invalid_player_name

(** [default_path ()] is the local data file used when no path is supplied.
    It uses [XDG_DATA_HOME], or [HOME/.local/share] as a fallback. *)
val default_path : unit -> string

(** [load ()] reads all saved records in leaderboard order. A missing file
    is treated as an empty leaderboard. Invalid files raise [Invalid_argument]
    rather than being silently ignored. An optional [path] can be provided,
    primarily for testing or alternate local storage locations. *)
val load : ?path:string -> unit -> entry list

(** [record_game ~player_name game] stores a completed game's score and
    returns the saved entry. It rejects incomplete games and blank or
    control-character-containing names. Each successful submission adds a
    record; it does not replace earlier records by the same player.

    Records are ordered by score descending, elapsed time ascending, mistakes
    ascending, then player name. Optional [path] overrides the default file.
    Filesystem errors are raised. *)
val record_game :
  ?path:string ->
  player_name:string ->
  Game.t ->
  (entry, submission_error) result
