val format_amount : Recipe.ingredient -> float -> string
(** [format_amount ing s] is [ing]'s amount and unit writen into a fraction
    after it is been scaled by [s]. *)

val ingredient_groups :
  Recipe.recipe -> int -> (string * (string * string) list) list
(** [ingredient_groups r n] is each ingredient section of [r] scaled from
    [Recipe.servings r] to [n] servings, as [(group, [(ammount "unit", item)])]
*)

val site_name : string -> string
(** [site_name url] is the website in [url] without "https://", "http://" or
    "www.", e.g. ["tasty.co"] for ["https://www.tasty.co/recipe/bread"]. *)

val toggle_choice : string list -> string -> string list
(** [toggle_choice current label] is the checked answers on a multi-choice
    question after clicking [label]. Clicking "None of these" or "Doesn't
    matter" leaves only that answer. Clicking any other answer unchecks those
    two and toggles [label] on or off. *)
