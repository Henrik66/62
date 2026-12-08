(** Interactive full-screen terminal UI built on lambda-term. The player
    selects a cell with the mouse or the arrow keys and types a digit.
    Entries are not marked right or wrong until the player presses c.
    Solving the puzzle asks for a name to save the score under, and b shows
    the saved scores. All
    game rules live in [Sudoku.Game]; this module only draws and reads
    input. *)

open Lwt.Syntax
module Game = Sudoku.Game
module Puzzles = Sudoku.Puzzles

(* Screen layout. The grid's top-left corner is at ([top], [left]). Each
   cell is 3 characters wide (" 5 ") and one line tall, with a border line
   or column between each box. The board is n-by-n with boxes [h] rows tall
   and [w] columns wide (see [Sudoku.Solver.box_dims]), so every layout
   function takes the board size [n]. *)
let top = 2
let left = 2
(** [box n] is the [(height, width)] of one box on an n-by-n board. *)
let box n = Sudoku.Solver.box_dims n

(** [grid_height n] is how many screen lines an n-by-n grid takes. *)
let grid_height n =
  let h, _ = box n in
  n + (n / h) + 1

(** [cell_y n r] is the screen row of grid row [r]. *)
let cell_y n r =
  let h, _ = box n in
  top + 1 + r + (r / h)

(** [cell_x n c] is the screen column where grid column [c] starts. *)
let cell_x n c =
  let _, w = box n in
  left + 1 + (3 * c) + (c / w)

(** [find n p] is [Some i] for the first [i] in 0..n-1 with [p i], else
    [None]. *)
let find n p = List.find_opt p (List.init n Fun.id)

(** [cell_at n y x] is [Some (row, col)] if screen position ([y], [x]) is
    inside a cell of an n-by-n grid, or [None] if it is on a border or
    outside the grid. *)
let cell_at n y x =
  match
    ( find n (fun r -> cell_y n r = y),
      find n (fun c -> x >= cell_x n c && x < cell_x n c + 3) )
  with
  | Some r, Some c -> Some (r, c)
  | _ -> None

let zs = Zed_string.of_utf8
let plain = LTerm_style.none
let given_style = { plain with bold = Some true }
let correct_style = { plain with foreground = Some LTerm_style.lblue }
let unchecked_style = { plain with foreground = Some LTerm_style.white }
let wrong_style = { plain with foreground = Some LTerm_style.lred; bold = Some true }
let dim_style = { plain with foreground = Some LTerm_style.lblack }
let win_style = { plain with foreground = Some LTerm_style.lgreen; bold = Some true }

(** [draw_borders ctx n] draws the lines around every box of an n-by-n
    grid: a horizontal line above and below each band of boxes, and a [|]
    on each row at the left and right edge of each box. *)
let draw_borders ctx n =
  let h, w = box n in
  let segment = String.make (3 * w) '-' ^ "+" in
  let line = "+" ^ String.concat "" (List.init (n / w) (fun _ -> segment)) in
  for k = 0 to n / h do
    LTerm_draw.draw_string ctx (top + ((h + 1) * k)) left (zs line)
  done;
  for r = 0 to n - 1 do
    for k = 0 to n / w do
      LTerm_draw.draw_string ctx (cell_y n r) (left + (((3 * w) + 1) * k)) (zs "|")
    done
  done

let draw_cell ctx game r c =
  let n = Game.size game in
  let text, style =
    match Game.cell game r c with
    | Game.Given n -> (Printf.sprintf " %d " n, given_style)
    | Game.Correct n -> (Printf.sprintf " %d " n, correct_style)
    | Game.Wrong n -> (Printf.sprintf " %d " n, wrong_style)
    | Game.Unchecked n -> (Printf.sprintf " %d " n, unchecked_style)
    | Game.Empty -> (" . ", dim_style)
  in
  let style =
    if Game.cursor game = (r, c) then { style with reverse = Some true }
    else style
  in
  LTerm_draw.draw_string ctx (cell_y n r) (cell_x n c) ~style (zs text)

(** What the screen is for right now. *)
type mode =
  | Playing  (** The board, taking moves. *)
  | Naming of string
      (** The puzzle was just solved and the player is typing the name
          (so far) to save the score under. *)
  | Scores of (Sudoku.Leaderboard.entry list, string) result
      (** The saved scores, or why they could not be read. *)

(** Everything on screen: the game, its difficulty, the level the next
    new game will use, and a one-line message (a hint's reason or a
    prompt). [confirm_new] is [true] after one press of n while a game is
    in progress, so a second press is needed before that game is thrown
    away. [saved] is the leaderboard entry for this game once it is saved,
    so the scores screen can highlight it. *)
type state = {
  game : Game.t;
  difficulty : string;
  next_level : Puzzles.level;
  message : string option;
  confirm_new : bool;
  mode : mode;
  saved : Sudoku.Leaderboard.entry option;
}

(** [level_label l] is like ["Medium (9x9)"]. *)
let level_label l =
  let n = Puzzles.size_of_level l in
  Printf.sprintf "%s (%dx%d)" (Puzzles.level_name l) n n

(** [difficulty_name sudoku] is the chosen level of [sudoku] plus, on 9x9
    boards, the grader's rating of its clues. *)
let difficulty_name sudoku =
  let level = level_label (Puzzles.level sudoku) in
  if Puzzles.size sudoku <> 9 then level
  else
    let grid =
      Puzzles.get_puzzle sudoku |> List.map Array.of_list |> Array.of_list
    in
    let open Sudoku.AlternateSolver in
    match grade_puzzle grid with
    | Easy -> level ^ ", rated Easy"
    | Medium -> level ^ ", rated Medium"
    | Hard -> level ^ ", rated Hard"
    | Expert -> level ^ ", rated Expert"
    | Invalid -> level

let new_state sudoku =
  {
    game = Game.create sudoku;
    difficulty = difficulty_name sudoku;
    next_level = Puzzles.level sudoku;
    message = None;
    confirm_new = false;
    mode = Playing;
    saved = None;
  }

(** [next_in_cycle l] is the level after [l], wrapping from the hardest
    back to the easiest. *)
let next_in_cycle l =
  let rec after = function
    | x :: (y :: _ as rest) -> if x = l then y else after rest
    | _ -> List.hd Puzzles.levels
  in
  after Puzzles.levels

(** [hints_text n] is "no hints", "1 hint", or "[n] hints". *)
let hints_text = function
  | 0 -> "no hints"
  | 1 -> "1 hint"
  | n -> Printf.sprintf "%d hints" n

let draw_status ctx st =
  let game = st.game in
  let y = top + grid_height (Game.size game) + 1 in
  LTerm_draw.draw_string ctx y left ~style:dim_style
    (zs
       (Printf.sprintf "Click or arrows: select   1-%d: enter   0/Backspace: clear"
          (Game.size game)));
  LTerm_draw.draw_string ctx (y + 1) left ~style:dim_style
    (zs "c: check   h: hint   b: leaderboard   l: change level   n: new game   q: quit");
  LTerm_draw.draw_string ctx (y + 2) left ~style:dim_style
    (zs ("Next game: " ^ level_label st.next_level));
  (match st.message with
  | Some msg -> LTerm_draw.draw_string ctx (y + 5) left (zs msg)
  | None -> ());
  let y = y + 4 in
  if Game.is_complete game then (
    LTerm_draw.draw_string ctx y left ~style:win_style
      (zs
         (Printf.sprintf "Solved! %s puzzle, %s used, score %d."
            st.difficulty
            (hints_text (Game.hints_used game))
            (Game.score game)));
    match st.mode with
    | Naming name ->
        LTerm_draw.draw_string ctx (y + 2) left
          (zs ("Your name for the leaderboard: " ^ name ^ "_"));
        LTerm_draw.draw_string ctx (y + 3) left ~style:dim_style
          (zs "Enter: save   Esc: skip")
    | Playing | Scores _ -> ())
  else
    match Game.wrong_count game with
    | 0 -> ()
    | n ->
        let msg =
          Printf.sprintf "%d wrong %s (shown in red)" n
            (if n = 1 then "entry" else "entries")
        in
        LTerm_draw.draw_string ctx y left ~style:wrong_style (zs msg)

(** [draw_scores ctx st scores] draws the leaderboard screen, with this
    game's saved entry (if any) highlighted. *)
let draw_scores ctx st scores =
  LTerm_draw.draw_string ctx 0 left ~style:given_style (zs "Leaderboard");
  let y = top in
  let after =
    match scores with
    | Error why ->
        LTerm_draw.draw_string ctx y left ~style:wrong_style
          (zs ("Could not read the leaderboard: " ^ why));
        y + 2
    | Ok [] ->
        LTerm_draw.draw_string ctx y left
          (zs "No scores yet. Solve a puzzle to get on the board.");
        y + 2
    | Ok entries ->
        let lines = Scores.table ?highlight:st.saved entries in
        List.iteri
          (fun i (line, mine) ->
            let style =
              if i = 0 then dim_style else if mine then win_style else plain
            in
            LTerm_draw.draw_string ctx (y + i) left ~style (zs line))
          lines;
        y + List.length lines + 1
  in
  (match st.message with
  | Some msg -> LTerm_draw.draw_string ctx after left (zs msg)
  | None -> ());
  LTerm_draw.draw_string ctx (after + 2) left ~style:dim_style
    (zs ("Saved in " ^ Scores.location ()));
  LTerm_draw.draw_string ctx (after + 3) left ~style:dim_style
    (zs "Press any key to go back.")

let draw st ui matrix =
  let game = st.game in
  let ctx = LTerm_draw.context matrix (LTerm_ui.size ui) in
  LTerm_draw.clear ctx;
  match st.mode with
  | Scores scores -> draw_scores ctx st scores
  | Playing | Naming _ ->
  LTerm_draw.draw_string ctx 0 left ~style:given_style (zs "Sudoku");
  LTerm_draw.draw_string ctx 0 (left + 9)
    (zs
       (Printf.sprintf "%s   Hints used: %d" st.difficulty
          (Game.hints_used game)));
  let n = Game.size game in
  draw_borders ctx n;
  for r = 0 to n - 1 do
    for c = 0 to n - 1 do
      draw_cell ctx game r c
    done
  done;
  draw_status ctx st

(** [handle_naming st name ev] is the state after [ev] while the player is
    typing [name] to save a solved game. Enter saves and shows the
    leaderboard; Esc skips saving. *)
let handle_naming st name ev =
  let naming name = Some { st with mode = Naming name; message = None } in
  match ev with
  | LTerm_event.Key k -> (
      match LTerm_key.code k with
      | LTerm_key.Escape ->
          Some
            {
              st with
              mode = Playing;
              message =
                Some "Score not saved. n: new game   b: leaderboard   q: quit";
            }
      | LTerm_key.Enter -> (
          match Scores.save ~player_name:name st.game with
          | Ok entry ->
              Some
                {
                  st with
                  mode = Scores (Scores.load ());
                  saved = Some entry;
                  message = Some "Saved! Press n afterwards for a new game.";
                }
          | Error why -> Some { st with message = Some why })
      | LTerm_key.Backspace ->
          let z = Zed_string.of_utf8 name in
          let len = Zed_string.length z in
          if len = 0 then Some st
          else naming (Zed_string.to_utf8 (Zed_string.sub ~pos:0 ~len:(len - 1) z))
      | LTerm_key.Char u ->
          if
            Zed_string.length (Zed_string.of_utf8 name) >= Scores.max_name
            || Uchar.to_int u < 0x20
          then Some st
          else
            let buf = Buffer.create 4 in
            Buffer.add_utf_8_uchar buf u;
            naming (name ^ Buffer.contents buf)
      | _ -> Some st)
  | _ -> Some st

(** [handle_playing st ev] is [Some st'] where [st'] is the screen state
    after event [ev] on the board, or [None] if [ev] means the player wants
    to quit. Any action other than b, c, h, l or n clears the message and
    cancels a pending new game. *)
let handle_playing st ev =
  let game = st.game in
  let play g = Some { st with game = g; message = None; confirm_new = false } in
  match ev with
  | LTerm_event.Key k -> (
      match LTerm_key.code k with
      | LTerm_key.Escape -> None
      | LTerm_key.Up -> play (Game.move game (-1) 0)
      | LTerm_key.Down -> play (Game.move game 1 0)
      | LTerm_key.Left -> play (Game.move game 0 (-1))
      | LTerm_key.Right -> play (Game.move game 0 1)
      | LTerm_key.Backspace | LTerm_key.Delete -> play (Game.clear game)
      | LTerm_key.Char u -> (
          match Uchar.to_int u with
          | 0x71 | 0x51 -> None (* q or Q *)
          | 0x62 | 0x42 ->
              (* b or B: show the leaderboard *)
              Some
                {
                  st with
                  mode = Scores (Scores.load ());
                  message = None;
                  confirm_new = false;
                }
          | 0x63 | 0x43 ->
              (* c or C: mark every entry right or wrong *)
              let g = Game.check game in
              let message =
                if Game.wrong_count g > 0 then None
                  (* the status line already counts the red cells *)
                else if Game.unchecked_count game = 0 then
                  Some "Nothing new to check."
                else Some "Checked: everything entered so far is correct."
              in
              Some { st with game = g; message; confirm_new = false }
          | 0x68 | 0x48 ->
              (* h or H *)
              let g, reason = Game.hint game in
              Some
                {
                  st with
                  game = g;
                  message = Some ("Hint: " ^ reason);
                  confirm_new = false;
                }
          | 0x6E | 0x4E ->
              (* n or N *)
              if st.confirm_new || Game.is_complete game then
                Some (new_state (Puzzles.generate ~level:st.next_level ()))
              else
                Some
                  {
                    st with
                    confirm_new = true;
                    message =
                      Some "Press n again to start a new game. This one will be lost.";
                  }
          | 0x6C | 0x4C ->
              (* l or L: choose the level for the next new game *)
              let next_level = next_in_cycle st.next_level in
              Some
                {
                  st with
                  next_level;
                  confirm_new = false;
                  message =
                    Some
                      (Printf.sprintf "Next game: %s. Press n to start it."
                         (level_label next_level));
                }
          | 0x30 -> play (Game.clear game) (* 0 *)
          | d when d >= 0x31 && d <= 0x39 -> play (Game.enter game (d - 0x30))
          | _ -> Some st)
      | _ -> Some st)
  | LTerm_event.Mouse m when LTerm_mouse.button m = LTerm_mouse.Button1 -> (
      match cell_at (Game.size game) (LTerm_mouse.row m) (LTerm_mouse.col m) with
      | Some (r, c) -> play (Game.select game r c)
      | None -> Some st)
  | _ -> Some st

(** [handle st ev] is [Some st'] where [st'] is the screen state after
    event [ev], or [None] if the player wants to quit. Solving the puzzle
    on the board moves to asking for a name; any key on the leaderboard
    goes back to the board. *)
let handle st ev =
  match st.mode with
  | Naming name -> handle_naming st name ev
  | Scores _ -> (
      match ev with
      | LTerm_event.Key _ -> Some { st with mode = Playing; message = None }
      | _ -> Some st)
  | Playing -> (
      match handle_playing st ev with
      | Some st' when Game.is_complete st'.game && not (Game.is_complete st.game) ->
          Some { st' with mode = Naming "" }
      | result -> result)

let rec loop ui state =
  let* ev = LTerm_ui.wait ui in
  match handle !state ev with
  | None -> Lwt.return_unit
  | Some st ->
      state := st;
      LTerm_ui.draw ui;
      loop ui state

(** [run sudoku] plays [sudoku] full-screen until the player quits. Requires:
    standard input and output are a terminal. *)
let run sudoku =
  let* term = Lazy.force LTerm.stdout in
  let state = ref (new_state sudoku) in
  let* ui = LTerm_ui.create term (fun ui matrix -> draw !state ui matrix) in
  let* () = LTerm.enable_mouse term in
  Lwt.finalize
    (fun () -> loop ui state)
    (fun () ->
      let* () = LTerm.disable_mouse term in
      LTerm_ui.quit ui)
