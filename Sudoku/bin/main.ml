(** Entry point. Starts the full-screen UI, or the line-based text mode when
    run with [--text] or when not attached to an interactive terminal.
    [--level NAME] picks the starting difficulty (tiny, beginner, easy,
    medium, hard, or expert); the default is hard. *)

(** [level_arg ()] is the level named after [--level] on the command line,
    or [Hard] if there is none. Exits with a message on an unknown name. *)
let level_arg () =
  let module P = Sudoku.Puzzles in
  let rec scan = function
    | "--level" :: name :: _ -> (
        match P.level_of_string name with
        | Some l -> l
        | None ->
            prerr_endline
              ("Unknown level '" ^ name ^ "'. Choose one of: "
              ^ String.concat ", "
                  (List.map
                     (fun l -> String.lowercase_ascii (P.level_name l))
                     P.levels));
            exit 2)
    | _ :: rest -> scan rest
    | [] -> P.Hard
  in
  scan (Array.to_list Sys.argv)

let () =
  let text_mode =
    Array.mem "--text" Sys.argv
    || not (Unix.isatty Unix.stdin && Unix.isatty Unix.stdout)
  in
  let sudoku = Sudoku.Puzzles.generate ~level:(level_arg ()) () in
  Lwt_main.run (if text_mode then Text_ui.run sudoku else Tui.run sudoku)
