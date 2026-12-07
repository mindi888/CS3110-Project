(**Parses json files into recipes and recipe types*)

type recipe
(**Type representation of a recipe *)

type flavor =
  | Sweet
  | Savory  (**Variant types that represent possible recipe flavors*)

type restrictions =
  | Vegan
  | Vegetarian
  | Halal
  | Kosher  (**Variant types that represent dietary restrictions *)

type allergens =
  | Gluten
  | Dairy
  | Meat
  | Poultry
  | Fish
  | Shellfish
  | Nuts
  | Sesame
  | Eggs
  | Soy  (**Variant types of allergens *)

type occasions =
  | Dessert
  | Breakfast
  | Dinner
  | Lunch
  | Snack
  | Party
  | SideDish  (**Variant types of occasions *)

type ingredient = {
  item : string;  (**Name of ingredient*)
  amount : float;  (**Amount of ingredient required as a float value*)
  unit : string;
      (**Measurment unit of ingredient required, empty string if no unit*)
}
(**Type representation of an ingredient required for the recipe*)

val create : Yojson.Basic.t -> recipe
(**[create s] parses one recipie that is written on a json file and returns a
   recipe object*)

val load_all : string -> recipe list
(** [load_all dir] returns a list of recpie objects that represent all recipes
    (json files) in the directory [dir] (Used for testing purposes) *)

val get_name : recipe -> string
(** [get_name r] returns the name of the recipe [r]*)

val get_flavor : recipe -> flavor
(** [get_flavor r] returns the flavor of the recipe [r], sweet or savory*)

val get_allergens : recipe -> allergens list
(** [get_allergens r] returns a list of food allergens that are contianed in the
    recipe [r] *)

val get_restrict : recipe -> restrictions list
(** [get_restrict r] returns a list of religious/deitary restrictions rules it
    meets in recipe [r] *)

val get_occasions : recipe -> occasions list
(** [get_occasions r] returns a list of possible occasions the recipes can
    qualify for[r] *)

val cook_time : recipe -> int
(** [cook_time r] returns the cooking time in minutes of the recipe [r]*)

val servings : recipe -> int
(** [servings r] returns the number of servings in the recipie [r]*)

val get_ing : recipe -> (string * ingredient list) list
(** [get_ing r] returns a list of ingredients required for the recipie seperated
    by catagory. Such as wet and dry or cheese sauce and crust*)

val get_directions : recipe -> string list
(** [get_directions r] returns a string list of all the instructions in
    chronological order*)

val scale : ingredient -> float -> ingredient
(** [scale i s] returns a new ingredient object with the amount of ingredients
    scaled by [s] to the nearest us measurment value. The smallest possible
    value will be 1/16. Ingredients that have units lbs and oz are not rounded
    and units of Fillets, Cloves, Pieces, box, Cubes will be rounded to the
    nearest integer. Requires s >= 0 *)

val shuffle : recipe list -> recipe list
(** [shuffle l] shuffles a list of recipes that are in alphabedical order*)
