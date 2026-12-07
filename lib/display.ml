open Recipe

(** Prints a row of 52 dashes. It's a divider so the screen looks tidy. *)
let line () = print_endline (String.make 52 '-')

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

let get_username () =
  print_string "Enter username: ";
  flush stdout;
  match read_line_opt () with
  | None -> exit 0
  | Some username ->
      Database.get_or_create_user username;
      username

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

(* Number-to-text part, moved unchanged from web/main.ml (was format_amount). *)
let amount_text x =
  if x <= 0. then ""
  else
    let whole = int_of_float x in
    let rem = x -. float_of_int whole in
    let fractions =
      [
        (0., "");
        (0.0625, "1/16");
        (0.125, "1/8");
        (0.25, "1/4");
        (1. /. 3., "1/3");
        (0.375, "3/8");
        (0.5, "1/2");
        (0.625, "5/8");
        (2. /. 3., "2/3");
        (0.75, "3/4");
        (0.875, "7/8");
        (1., "+1");
      ]
    in
    match
      List.find_opt (fun (v, _) -> Float.abs (rem -. v) < 0.03) fractions
    with
    | Some (_, "+1") -> string_of_int (whole + 1)
    | Some (_, "") when whole > 0 -> string_of_int whole
    | Some (_, frac) when frac <> "" ->
        if whole = 0 then frac else string_of_int whole ^ " " ^ frac
    | _ -> Printf.sprintf "%.2g" x

let format_amount (ing : Recipe.ingredient) s =
  let scaled = Recipe.scale ing s in
  let amount =
    if scaled.unit = "Oz" || scaled.unit = "lbs" then
      Printf.sprintf "%g" scaled.amount
    else amount_text scaled.amount
  in
  String.trim (amount ^ " " ^ scaled.unit)

let ingredient_groups r n =
  let ratio = float_of_int n /. float_of_int (max 1 (Recipe.servings r)) in
  let line (ing : Recipe.ingredient) = (format_amount ing ratio, ing.item) in
  List.map
    (fun (title, items) -> (title, List.map line items))
    (Recipe.get_ing r)

let site_name url =
  (* moved unchanged from web/main.ml *)
  let strip prefix s =
    if String.starts_with ~prefix s then
      String.sub s (String.length prefix)
        (String.length s - String.length prefix)
    else s
  in
  let host = url |> strip "https://" |> strip "http://" |> strip "www." in
  match String.index_opt host '/' with
  | Some i -> String.sub host 0 i
  | None -> host

let exclusive_labels = [ "None of these"; "Doesn't matter" ]

let toggle_choice current label =
  if List.mem label exclusive_labels then [ label ]
  else
    let others =
      List.filter (fun l -> not (List.mem l exclusive_labels)) current
    in
    if List.mem label others then List.filter (fun l -> l <> label) others
    else others @ [ label ]
