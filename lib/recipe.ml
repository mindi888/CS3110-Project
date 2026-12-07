open Yojson.Basic.Util

let () = Random.self_init ()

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

type recipe = {
  name : string;
  flavor : flavor;
  allergens : allergens list;
  restricts : restrictions list;
  occasion : occasions list;
  cook_time : int;
  servings : int;
  ingredients : (string * ingredient list) list;
  directions : string list;
}
(** AF: Recipe is represented in the record [{name; flavor; ...; directions}].
    [ingredients] maps each ingredient group (ie "Wet") to the ingredients in
    that group, and [directions] lists the steps in order. [cook_time] is in
    minutes and [servings] is how many people it serves.

    RI: [name] is non-empty string. [cook_time > 0] and [servings >= 1]. Every
    ingredient amount is > 0. [directions] is non-empty. [allergens],
    [restricts] and [occasion] contain no duplicates. *)

(** [flavor_to_str f] converts string value [f] into flavor type, raises error
    if string doesn't match*)
let flavor_to_str = function
  | "sweet" -> Sweet
  | "savory" -> Savory
  | _ -> failwith "not a valid type restrictions"

(** [restrict r] converts string value [r] into restriction type, raises error
    if string doesn't match*)
let restrict = function
  | "vegan" -> Vegan
  | "vegetarian" -> Vegetarian
  | "halal" -> Halal
  | "kosher" -> Kosher
  | _ -> failwith "not a valid type restrictions"

(**[allergy a] matches the allergy [a] to a allergy variant type*)
let allergy = function
  | "gluten" -> Gluten
  | "dairy" -> Dairy
  | "meat" -> Meat
  | "poultry" -> Poultry
  | "fish" -> Fish
  | "shellfish" -> Shellfish
  | "nuts" -> Nuts
  | "sesame" -> Sesame
  | "eggs" -> Eggs
  | "soy" -> Soy
  | _ -> failwith "not a valid type allergy"

(**[occasion o] matches the occasion [o] to a occasion variant type*)
let occasion = function
  | "snack" -> Snack
  | "side dish" -> SideDish
  | "lunch" -> Lunch
  | "dinner" -> Dinner
  | "dessert" -> Dessert
  | "party" -> Party
  | "breakfast" -> Breakfast
  | _ -> failwith "not a valid occasion"

(**[parse_ingredients ing] parses all the ingredients that is written in a
   written file and returns a list of ingredient objects*)
let parse_ingredients ing =
  ing
  |> List.map (fun (g, i) -> (g, i |> to_list))
  |> List.map (fun (g, i) ->
      ( g,
        List.map
          (fun x ->
            {
              item = x |> member "item" |> to_string;
              amount = x |> member "amount" |> to_number;
              unit = x |> member "unit" |> to_string;
            })
          i ))

(**[create s] parses one recipie that is written on a json file and returns a
   recipe object*)
let create json =
  {
    name = json |> member "name" |> to_string;
    flavor = json |> member "flavor" |> to_string |> flavor_to_str;
    allergens =
      json |> member "allergens" |> to_list |> List.map to_string
      |> List.map allergy;
    restricts =
      json |> member "restrictions" |> to_list |> List.map to_string
      |> List.map restrict;
    occasion =
      json |> member "occasions" |> to_list |> List.map to_string
      |> List.map occasion;
    cook_time = json |> member "cooking_time_min" |> to_int;
    servings = json |> member "servings" |> to_int;
    ingredients = json |> member "ingredients" |> to_assoc |> parse_ingredients;
    directions = json |> member "directions" |> to_list |> List.map to_string;
  }

(** [load_all dir] returns a list of recpie objects that represent all recipes
    (json files) in the directory [dir]. (Used for testing purposes)*)
let load_all dir =
  Sys.readdir dir |> Array.to_list
  |> List.filter (fun f -> Filename.check_suffix f ".json")
  |> List.map (fun f -> Filename.concat dir f)
  |> List.map Yojson.Basic.from_file
  |> List.map create

(** [shuffle l] shuffles a list of recipes that are in alphabedical order*)
let shuffle (l : recipe list) = BatList.shuffle l

(** [get_name r] returns the name of the recipe [r]*)
let get_name r = r.name

(** [get_flavor r] returns the flavor of the recipe [r], sweet or savory*)
let get_flavor r = r.flavor

(** [get_restrict r] returns a list of religious/deitary restrictions rules it
    meets in recipe [r] *)
let get_restrict r = r.restricts

(** [get_allergens r] returns a list of food allergens that are contianed in the
    recipe [r] *)
let get_allergens r = r.allergens

(** [get_occasions r] returns a list of possible occasions the recipes can
    qualify for[r] *)
let get_occasions r = r.occasion

(** [cook_time r] returns the cooking time in minutes of the recipe [r]*)
let cook_time r = r.cook_time

(** [servings r] returns the number of servings in the recipie [r]*)
let servings r = r.servings

(** [get_ing r] returns a list of ingredients required for the recipie seperated
    by catagory. Such as wet and dry or cheese sauce and crust*)
let get_ing r = r.ingredients

(** [get_directions r] returns a string list of all the instructions in
    chronological order*)
let get_directions r = r.directions

(**[frac x] rounds the value [x] to the closest decimal point that is correlated
   to standard US measurement tools such as 1/4 cup or 1/3 tsp*)
let frac x =
  let fractions = [ 0.; 0.0625; 0.125; 0.25; 0.33; 0.5; 0.66; 0.75; 1. ] in
  let whole = Float.trunc x in
  let deci = x -. whole in
  let closest =
    List.fold_left
      (fun best n ->
        let diff = Float.abs (deci -. n) in
        if diff < Float.abs (deci -. best) then n else best)
      0.0 fractions
  in
  whole +. closest

(** [scale i s] returns a new ingredient object with the amount of ingredients
    scaled by [s] to the nearest us measurment value. The smallest possible
    value will be 1/16. Ingredients that have units lbs and oz are not rounded
    and units of Fillets, Cloves, Pieces, box, Cubes will be rounded to the
    nearest integer. Requires s >= 0 *)
let scale i s =
  if i.unit = "Oz" || i.unit = "lbs" then
    {
      i with
      amount = Float.max 0.125 (Float.round (i.amount *. s *. 100.) /. 100.);
    }
  else
    let x = i.amount *. s in
    match i.unit with
    | "" | "Fillets" | "Cloves" | "Pieces" | "Box" | "Cubes" ->
        { i with amount = Float.max 1. (Float.round x) }
    | _ -> { i with amount = Float.max 0.0625 (frac x) }
