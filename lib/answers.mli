(** The answers a user gave to the questionnaire. Flavor, allergens,
    restrictions, and occasions use [Recipe]'s variant types, so they can be
    compared directly against a recipe's fields. *)

(** {1 Options tables}

    Each table pairs the label shown to the user with the value that label
    stands for. *)

val flavor_options : (string * Recipe.flavor option) list
(** Flavor labels. ["No preference"] maps to [None]. *)

val allergens_options : (string * Recipe.allergens list) list
(** Allergen labels, e.g. ["Gluten"] maps to [[Recipe.Gluten]].
    ["None of these"] maps to [[]]. *)

val restrict_options : (string * Recipe.restrictions list) list
(** Dietary restriction labels, e.g. ["Vegan"] maps to [[Recipe.Vegan]].
    ["None of these"] maps to [[]]. *)

val time_options : (string * int) list
(** Cooking time labels mapped to a maximum in minutes. ["Doesn't matter"] maps
    to [max_int]. *)

val serving_options : (string * int) list
(** Serving labels mapped to a number of servings. *)

val occasion_options : (string * Recipe.occasions list) list
(** Occasion labels, e.g. ["Side dish"] maps to [[Recipe.SideDish]].
    ["Doesn't matter"] maps to [[]]. *)

type answers

val make :
  flavor:Recipe.flavor option ->
  allergens:Recipe.allergens list ->
  restrict:Recipe.restrictions list ->
  time:int ->
  serving:int ->
  occasion:Recipe.occasions list ->
  answers
(** [make ~flavor ~allergens ~restrict ~time ~serving ~occasion] is the answers with
    flavor preference [flavor] ([None] for no preference), allergens to avoid
    [allergens], dietary restrictions a recipe must meet [restrict], maximum
    cooking time [time] in minutes, [serving] servings, and occasions
    [occasion] (empty means any).
    Raises: [Invalid_argument] if [time < 1] or [serving < 1]. *)

val get_flavor : answers -> Recipe.flavor option
(** [get_flavor a] is the flavor preference in [a], e.g. [Some Recipe.Sweet];
    [None] if the user has no preference. *)

val get_allergens : answers -> Recipe.allergens list
(** [get_allergens a] is the allergens to avoid in [a], e.g.
    [[Recipe.Gluten; Recipe.Nuts]]; [[]] if there are none. *)

val get_restrict : answers -> Recipe.restrictions list
(** [get_restrict a] is the dietary restrictions a recipe must meet in [a],
    e.g. [[Recipe.Vegan; Recipe.Kosher]]; [[]] if there are none. *)

val get_time : answers -> int
(** [get_time a] is the maximum cooking time in minutes in [a]; [max_int] if the
    user has no limit. *)

val get_serving : answers -> int
(** [get_serving a] is the number of servings in [a]. *)

val get_occasion : answers -> Recipe.occasions list
(** [get_occasion a] is the occasions in [a], e.g.
    [[Recipe.Dessert; Recipe.Party]]; [[]] means any occasion. *)

