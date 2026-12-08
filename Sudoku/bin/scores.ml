(** Leaderboard helpers shared by the full-screen and text UIs: saving a
    finished game and laying out the saved scores as lines of text. The
    scores live in a local file (see [Sudoku.Leaderboard.default_path]). *)

module Leaderboard = Sudoku.Leaderboard

(** How many rows [table] shows. *)
let shown = 10

(** Longest name the UIs let a player type. *)
let max_name = 20

(** [location ()] is where scores are saved, for showing to the player. *)
let location () =
  match Leaderboard.default_path () with
  | path -> (
      match Sys.getenv_opt "HOME" with
      | Some home
        when home <> ""
             && String.starts_with ~prefix:(home ^ "/") path ->
          "~" ^ String.sub path (String.length home)
            (String.length path - String.length home)
      | _ -> path)
  | exception Invalid_argument _ -> "(no HOME set, so scores cannot be saved)"

(** [describe exn] is a short reason for a storage error, or re-raises
    [exn] if it is not one. *)
let describe = function
  | Sys_error msg | Failure msg | Invalid_argument msg -> msg
  | Unix.Unix_error (err, _, _) -> Unix.error_message err
  | exn -> raise exn

(** [load ()] is every saved score in leaderboard order, or [Error why] if
    the file cannot be read. *)
let load () = try Ok (Leaderboard.load ()) with exn -> Error (describe exn)

(** [save ~player_name game] saves finished [game] under [player_name] and
    is the saved entry, or [Error why] if the name is not allowed or the
    file cannot be written. *)
let save ~player_name game =
  match Leaderboard.record_game ~player_name game with
  | Ok entry -> Ok entry
  | Error Leaderboard.Empty_player_name -> Error "Type a name first."
  | Error Leaderboard.Invalid_player_name ->
      Error "Names cannot contain control characters."
  | Error Leaderboard.Incomplete_game -> Error "The puzzle is not solved yet."
  | exception exn -> Error ("Could not save the score: " ^ describe exn)

let difficulty_name = function
  | Sudoku.AlternateSolver.Easy -> "Easy"
  | Sudoku.AlternateSolver.Medium -> "Medium"
  | Sudoku.AlternateSolver.Hard -> "Hard"
  | Sudoku.AlternateSolver.Expert -> "Expert"
  | Sudoku.AlternateSolver.Invalid -> "?"

(** [fit s] is [s] cut or padded to [max_name] characters. Counts UTF-8
    code points, not bytes, so accented names line up. *)
let fit s =
  let z = Zed_string.of_utf8 s in
  let len = Zed_string.length z in
  if len > max_name then Zed_string.to_utf8 (Zed_string.sub ~pos:0 ~len:max_name z)
  else s ^ String.make (max_name - len) ' '

let header =
  Printf.sprintf "%3s  %s  %-10s %6s %9s" "#" (fit "Name") "Difficulty"
    "Score" "Mistakes"

let row rank (e : Leaderboard.entry) =
  Printf.sprintf "%3d  %s  %-10s %6d %9d" rank (fit e.player_name)
    (difficulty_name e.difficulty) e.score e.mistakes

(** [table ?highlight entries] is the leaderboard as [(line, mine)] pairs:
    a header and the top [shown] entries, where [mine] marks the row for
    [highlight]. If [highlight] ranks below the top rows, its row is added
    after a gap so the player can still see where they placed. *)
let table ?highlight entries =
  let ranked = List.mapi (fun i e -> (i + 1, e)) entries in
  (* The first matching row, in case two saved entries are identical. *)
  let mine =
    match highlight with
    | None -> None
    | Some h -> Option.map fst (List.find_opt (fun (_, e) -> e = h) ranked)
  in
  let line (k, e) = (row k e, mine = Some k) in
  let top = List.filter (fun (k, _) -> k <= shown) ranked in
  let below =
    match mine with
    | Some k when k > shown -> [ ("  ...", false); line (k, List.nth entries (k - 1)) ]
    | _ -> []
  in
  let lines = List.map line top in
  ((header, false) :: lines) @ below
