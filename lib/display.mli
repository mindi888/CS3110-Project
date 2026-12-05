(** [welcome ()] prints the welcome message at the top of the program. It takes
    nothing and returns nothing. It only prints. *)
val welcome : unit -> unit

(** [collect_answers ()] asks the user all recipe preference questions, creates
    an [Answers.answers] value from their responses, and gives the user the
    option to save those answers as their preferences. Returns the answers
    selected by the user. *)
val collect_answers : string -> Answers.answers

(** [final_answers ()] checks whether saved preferences exist.

    If saved preferences exist, it asks the user whether they want to use them.
    If the user chooses yes, it returns the saved preferences. Otherwise, it
    calls [collect_answers ()] to collect new answers. If no saved preferences
    exist, it also calls [collect_answers ()]. *)
val final_answers : unit -> Answers.answers

(** [show_recipe_names rs] prints a numbered list of the recipe names in [rs].
    If the list is empty, it prints "No recipes matched" instead. *)
val show_recipe_names : Recipe.recipe list -> unit

(** [show_scored_recipes scored] prints a numbered list of the recipes in
    [scored] in the order given, with each recipe's score and the explanation
    for that score. If the list is empty, it prints "No recipes matched"
    instead. *)
val show_scored_recipes : Scoring.scored_recipe list -> unit

(** [ask_restart ()] asks "Start over?" and returns [true] for yes, [false] for
    no. It keeps asking until the user types y or n. *)
val ask_restart : unit -> bool

val format_amount : Recipe.ingredient -> float -> string
(** [format_amount ing s] is [ing]'s amount and unit after
    [Recipe.scale ing s], written the way a recipe would, e.g. ["1½ cups"] or
    ["2"]. Amounts not close to an eighth or a third use two significant
    digits. *)

val ingredient_groups :
  Recipe.recipe -> int -> (string * (string * string) list) list
(** [ingredient_groups r n] is each ingredient section of [r] scaled from
    [Recipe.servings r] to [n] servings, as [(title, [(amount, item)])], e.g.
    [[("Sauce", [("1½ cups", "flour"); ("2", "eggs")])]]. *)

val site_name : string -> string
(** [site_name url] is the website in [url] without "https://", "http://" or
    "www.", e.g. ["tasty.co"] for ["https://www.tasty.co/recipe/bread"]. *)

val toggle_choice : string list -> string -> string list
(** [toggle_choice current label] is the checked answers on a multi-choice
    question after clicking [label]. Clicking "None of these" or
    "Doesn't matter" leaves only that answer. Clicking any other answer
    unchecks those two and toggles [label] on or off. *)