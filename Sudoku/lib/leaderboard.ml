type entry = {
  player_name : string;
  difficulty : AlternateSolver.difficulty;
  score : int;
  elapsed_seconds : int;
  mistakes : int;
}

type submission_error =
  | Incomplete_game
  | Empty_player_name
  | Invalid_player_name

let header = "sudoku-leaderboard-v1"

let default_path () =
  let data_home =
    match Sys.getenv_opt "XDG_DATA_HOME" with
    | Some path when path <> "" -> path
    | _ -> (
        match Sys.getenv_opt "HOME" with
        | Some home when home <> "" -> Filename.concat home ".local/share"
        | _ ->
            invalid_arg
              "Leaderboard.default_path: XDG_DATA_HOME or HOME must be set")
  in
  Filename.concat (Filename.concat data_home "sudoku") "leaderboard.tsv"

let safe_name_char = function
  | 'a' .. 'z' | 'A' .. 'Z' | '0' .. '9' | '-' | '_' | '.' | '~' -> true
  | _ -> false

let encode_name name =
  let buffer = Buffer.create (String.length name) in
  String.iter
    (fun c ->
      if safe_name_char c then Buffer.add_char buffer c
      else Buffer.add_string buffer (Printf.sprintf "%%%02X" (Char.code c)))
    name;
  Buffer.contents buffer

let hex_value = function
  | '0' .. '9' as c -> Char.code c - Char.code '0'
  | 'a' .. 'f' as c -> Char.code c - Char.code 'a' + 10
  | 'A' .. 'F' as c -> Char.code c - Char.code 'A' + 10
  | _ -> invalid_arg "Leaderboard: invalid percent-encoded player name"

let decode_name encoded =
  let buffer = Buffer.create (String.length encoded) in
  let rec decode index =
    if index < String.length encoded then
      if encoded.[index] = '%' then (
        if index + 2 >= String.length encoded then
          invalid_arg "Leaderboard: incomplete percent-encoded player name";
        let high = hex_value encoded.[index + 1] in
        let low = hex_value encoded.[index + 2] in
        Buffer.add_char buffer (Char.chr ((high * 16) + low));
        decode (index + 3))
      else if safe_name_char encoded.[index] then (
        Buffer.add_char buffer encoded.[index];
        decode (index + 1))
      else invalid_arg "Leaderboard: invalid unescaped player-name character"
  in
  decode 0;
  Buffer.contents buffer

let difficulty_to_string = function
  | AlternateSolver.Easy -> "easy"
  | AlternateSolver.Medium -> "medium"
  | AlternateSolver.Hard -> "hard"
  | AlternateSolver.Expert -> "expert"
  | AlternateSolver.Invalid ->
      invalid_arg "Leaderboard: cannot store an invalid puzzle difficulty"

let difficulty_of_string = function
  | "easy" -> AlternateSolver.Easy
  | "medium" -> AlternateSolver.Medium
  | "hard" -> AlternateSolver.Hard
  | "expert" -> AlternateSolver.Expert
  | _ -> invalid_arg "Leaderboard: invalid stored puzzle difficulty"

let compare_entries a b =
  let by_score = Int.compare b.score a.score in
  if by_score <> 0 then by_score
  else
    let by_time = Int.compare a.elapsed_seconds b.elapsed_seconds in
    if by_time <> 0 then by_time
    else
      let by_mistakes = Int.compare a.mistakes b.mistakes in
      if by_mistakes <> 0 then by_mistakes
      else String.compare a.player_name b.player_name

let parse_int field value =
  try int_of_string value
  with Failure _ -> invalid_arg ("Leaderboard: invalid stored " ^ field)

let parse_entry line =
  match String.split_on_char '\t' line with
  | [ name; difficulty; score; elapsed_seconds; mistakes ] ->
      let elapsed_seconds = parse_int "elapsed time" elapsed_seconds in
      let mistakes = parse_int "mistake count" mistakes in
      if elapsed_seconds < 0 || mistakes < 0 then
        invalid_arg "Leaderboard: stored time and mistakes must be non-negative";
      {
        player_name = decode_name name;
        difficulty = difficulty_of_string difficulty;
        score = parse_int "score" score;
        elapsed_seconds;
        mistakes;
      }
  | _ -> invalid_arg "Leaderboard: malformed stored record"

let read_entries path =
  if not (Sys.file_exists path) then []
  else
    let channel = open_in_bin path in
    Fun.protect
      ~finally:(fun () -> close_in_noerr channel)
      (fun () ->
        let file_header =
          try input_line channel
          with End_of_file ->
            invalid_arg "Leaderboard: missing file header"
        in
        if file_header <> header then
          invalid_arg "Leaderboard: unsupported or malformed file header";
        let rec read acc =
          match input_line channel with
          | line -> read (parse_entry line :: acc)
          | exception End_of_file -> List.sort compare_entries acc
        in
        read [])

let load ?(path = default_path ()) () = read_entries path

let rec ensure_directory path =
  if path = "" || path = "." then ()
  else if Sys.file_exists path then (
    if not (Sys.is_directory path) then
      failwith ("Leaderboard: storage path is not a directory: " ^ path))
  else (
    let parent = Filename.dirname path in
    if parent <> path then ensure_directory parent;
    Unix.mkdir path 0o755)

let write_entries path entries =
  let directory = Filename.dirname path in
  ensure_directory directory;
  let temporary_path =
    Filename.temp_file ~temp_dir:directory "leaderboard-" ".tmp"
  in
  let renamed = ref false in
  Fun.protect
    ~finally:(fun () ->
      if not !renamed && Sys.file_exists temporary_path then
        try Sys.remove temporary_path with Sys_error _ -> ())
    (fun () ->
      let channel = open_out_bin temporary_path in
      (try
         output_string channel (header ^ "\n");
         List.iter
           (fun entry ->
             Printf.fprintf channel "%s\t%s\t%d\t%d\t%d\n"
               (encode_name entry.player_name)
               (difficulty_to_string entry.difficulty)
               entry.score entry.elapsed_seconds entry.mistakes)
           entries;
         close_out channel
       with exn ->
         close_out_noerr channel;
         raise exn);
      Sys.rename temporary_path path;
      renamed := true)

let record_game ?(path = default_path ()) ~player_name game =
  if not (Game.is_complete game) then Error Incomplete_game
  else
    let player_name = String.trim player_name in
    if player_name = "" then Error Empty_player_name
    else if
      String.exists
        (fun c -> Char.code c < 0x20 || Char.code c = 0x7f)
        player_name
    then Error Invalid_player_name
    else
      let elapsed_seconds = Game.elapsed_whole_seconds game in
      let entry =
        {
          player_name;
          difficulty = Game.difficulty game;
          score = Game.score_at_elapsed_seconds game elapsed_seconds;
          elapsed_seconds;
          mistakes = Game.mistakes game;
        }
      in
      let entries = List.sort compare_entries (entry :: read_entries path) in
      write_entries path entries;
      Ok entry
