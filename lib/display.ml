open Recipebook

(** Prints a row of 52 dashes. It's a divider so the screen looks tidy. *)
let line () = print_endline (String.make 52 '-')

(** [welcome ()] prints the welcome message and divider lines for the terminal
    interface. *)
let welcome () =
  line ();
  print_endline "  Welcome to your personalized recipe book!";
  print_endline "  Answer a few questions and we'll find recipes for you.";
  line ()

(** Reads one line the user typed and trims extra spaces. Returns Some text if
    they typed something. Returns None if the input ended (Ctrl-D). This avoids
    a crash. *)
let read_line_opt () =
  try Some (String.trim (read_line ())) with End_of_file -> None

(** Shows prompt and waits for a whole number between lo and hi. If the user
    types letters, nothing, or a number that's too big or small, it says "Please
    enter a number from lo to hi" and asks again. It only returns once the
    number is valid. *)
let rec read_int_in_range ~lo ~hi prompt =
  print_string prompt;
  flush stdout;
  match read_line_opt () with
  | None -> exit 0
  | Some s -> (
      match int_of_string_opt s with
      | Some n when n >= lo && n <= hi -> n
      | _ ->
          Printf.printf "Please enter a number from %d to %d.\n" lo hi;
          read_int_in_range ~lo ~hi prompt)

(** Prints the answer choices as a numbered list: 1. Sweet, 2. Savory, and so
    on. options is a list of (label, value) pairs, and it only shows the labels.
*)
let print_choices options =
  List.iteri
    (fun i (label, _) -> Printf.printf "  %d. %s\n" (i + 1) label)
    options

(* Asks one question where the user picks exactly one answer (flavor, time,
   servings). It prints the question, shows the numbered choices, and reads
   their pick. Then it returns the value attached to that choice, not the label.
   For example, picking "Under 30 min" returns 30. *)
let ask_single q options =
  print_newline ();
  print_endline (Questions.get_prompt q);
  print_choices options;
  let n = read_int_in_range ~lo:1 ~hi:(List.length options) "> " in
  snd (List.nth options (n - 1))

(* Asks one question where the user can pick several answers (restrictions). The
   user types numbers separated by commas, like 1,3, or presses Enter to pick
   none. It returns all the chosen tags combined into one list with no
   duplicates. If any number is invalid, it asks again. *)
let rec ask_multi q options =
  print_newline ();
  print_endline (Questions.get_prompt q);
  print_choices options;
  print_string "Enter numbers separated by commas, or press Enter for none: ";
  flush stdout;
  match read_line_opt () with
  | None -> exit 0
  | Some "" -> []
  | Some s ->
      let n = List.length options in
      let nums =
        String.split_on_char ',' s
        |> List.map (fun p -> int_of_string_opt (String.trim p))
      in
      let valid = function
        | Some k -> k >= 1 && k <= n
        | None -> false
      in
      if List.for_all valid nums then
        nums |> List.filter_map Fun.id |> List.sort_uniq compare
        |> List.concat_map (fun k -> snd (List.nth options (k - 1)))
        |> List.sort_uniq compare
      else begin
        Printf.printf "Please enter numbers from 1 to %d, like 1,3.\n" n;
        ask_multi q options
      end

(** [ask_restart ()] asks whether the user wants to start over. Returns [true]
    for "y" or "yes" and [false] for "n", "no", or end of input. Invalid input
    causes the question to be asked again. *)
let rec ask_restart () =
  print_string "Start over? (y/n): ";
  flush stdout;
  match read_line_opt () with
  | None -> false
  | Some s -> (
      match String.lowercase_ascii s with
      | "y" | "yes" -> true
      | "n" | "no" -> false
      | _ ->
          print_endline "Please type y or n.";
          ask_restart ())

(** [ask_yes_no prompt] displays [prompt] and asks for a yes-or-no response.
    Returns [true] for "y" or "yes" and [false] for "n", "no", or end of input.
    Invalid input causes the prompt to be asked again. *)
let rec ask_yes_no prompt =
  print_string prompt;
  flush stdout;
  match read_line_opt () with
  | None -> false
  | Some s -> (
      match String.lowercase_ascii s with
      | "y" | "yes" -> true
      | "n" | "no" -> false
      | _ ->
          print_endline "Please type y or n.";
          ask_yes_no prompt)

(** [get_username ()] asks the user for a username, ensures that the user exists
    in the database, and returns the username. Exits the program if input ends.
*)
let get_username () =
  print_string "Enter username: ";
  flush stdout;
  match read_line_opt () with
  | None -> exit 0
  | Some username ->
      Database.get_or_create_user username;
      username

(** [collect_answers username] asks the user all preference questions and
    constructs an [Answers.answers] value. If the user chooses to save the
    answers, they are stored in the database for [username]. Returns the
    collected answers. *)
let collect_answers username =
  let allergens = ask_multi Questions.allergens_q Answers.allergens_options in
  let flavor = ask_single Questions.flavor_q Answers.flavor_options in
  let restrict = ask_multi Questions.restrict_q Answers.restrict_options in
  let time = ask_single Questions.time_q Answers.time_options in
  let serving = ask_single Questions.serving_q Answers.serving_options in
  let occasion = ask_multi Questions.occasion_q Answers.occasion_options in

  let answers =
    Answers.make ~flavor ~restrict ~time ~serving ~allergens ~occasion
  in

  if ask_yes_no "Save these answers as your preferences? (y/n): " then (
    Database.save_preferences username answers;
    print_endline "Preferences saved.");

  answers

(** [delete_account username] asks the user to confirm deletion of [username].
    If confirmed, removes the user's account and saved data from the database
    and returns [true]. Otherwise returns [false]. *)
let delete_account username =
  if
    ask_yes_no
      "Are you sure you want to delete your account and saved preferences? \
       (y/n): "
  then (
    Database.delete_user username;
    print_endline "Account deleted.";
    true)
  else false

(** [final_answers ()] initializes the database tables, asks for a username, and
    returns the answers that should be used. If saved preferences exist, the
    user may choose to reuse them; otherwise new answers are collected. *)
let final_answers () =
  Database.create_tables ();

  let username = get_username () in

  match Database.load_preferences username with
  | None -> collect_answers username
  | Some saved ->
      if ask_yes_no "Use your saved preferences? (y/n): " then saved
      else collect_answers username

(* Temporary: names only, since Recipe exposes only get_name for now. *)
let show_recipe_names rs =
  print_newline ();
  line ();
  (match rs with
  | [] -> print_endline "No recipes matched. Try changing an answer."
  | _ ->
      print_endline "Recipes that match:";
      List.iteri
        (fun i r -> Printf.printf "  %d. %s\n" (i + 1) (Recipe.get_name r))
        rs);
  line ()

(** [show_scored_recipes scored] prints the recipes in [scored] in ranked order,
    including each recipe's score and score explanation. If [scored] is empty,
    prints a message saying that no recipes matched. *)
let show_scored_recipes scored =
  print_newline ();
  line ();
  (match scored with
  | [] -> print_endline "No recipes matched. Try changing an answer."
  | _ ->
      print_endline "Recipes ranked for you:";
      List.iteri
        (fun i s ->
          let r = Scoring.get_recipe s in
          Printf.printf "  %d. %s (score: %d)\n" (i + 1) (Recipe.get_name r)
            (Scoring.get_score s);
          Printf.printf "     %s\n" (Scoring.explain_score s))
        scored);
  line ()
