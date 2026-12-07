open Recipebook

let db = lazy (Sqlite3.db_open "users.db")

let create_tables () =
  let users_sql =
    {|
    CREATE TABLE IF NOT EXISTS user_preferences (
      username TEXT PRIMARY KEY,
      flavor TEXT,
      restrictions TEXT,
      allergens TEXT,
      time INTEGER,
      serving INTEGER,
      occasion TEXT
    );
    |}
  in
  let saved_sql =
    {|
    CREATE TABLE IF NOT EXISTS saved_recipes (
      username TEXT,
      recipe_name TEXT,
      PRIMARY KEY (username, recipe_name)
    );
    |}
  in
  ignore (Sqlite3.exec (Lazy.force db) users_sql);
  ignore (Sqlite3.exec (Lazy.force db) saved_sql)

let user_exists username =
  let sql = "SELECT username FROM user_preferences WHERE username = ?;" in
  let stmt = Sqlite3.prepare (Lazy.force db) sql in

  ignore (Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT username));

  let result =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW -> true
    | _ -> false
  in

  ignore (Sqlite3.finalize stmt);
  result

let create_user username =
  let sql = "INSERT OR IGNORE INTO user_preferences (username) VALUES (?);" in
  let stmt = Sqlite3.prepare (Lazy.force db) sql in

  ignore (Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT username));
  ignore (Sqlite3.step stmt);
  ignore (Sqlite3.finalize stmt)

let get_or_create_user username =
  if not (user_exists username) then create_user username

let string_of_flavor = function
  | Some Recipe.Sweet -> "Sweet"
  | Some Recipe.Savory -> "Savory"
  | None -> "Either"

let flavor_of_string = function
  | "Sweet" -> Some Recipe.Sweet
  | "Savory" -> Some Recipe.Savory
  | _ -> None

let string_of_restriction = function
  | Recipe.Kosher -> "kosher"
  | Recipe.Vegan -> "vegan"
  | Recipe.Vegetarian -> "vegetarian"
  | Recipe.Halal -> "halal"

let restriction_of_string = function
  | "kosher" -> Recipe.Kosher
  | "vegan" -> Recipe.Vegan
  | "vegetarian" -> Recipe.Vegetarian
  | "halal" -> Recipe.Halal
  | _ -> failwith "Unknown restriction"

let string_of_allergen = function
  | Recipe.Gluten -> "gluten"
  | Recipe.Dairy -> "dairy"
  | Recipe.Eggs -> "eggs"
  | Recipe.Shellfish -> "shellfish"
  | Recipe.Fish -> "fish"
  | Recipe.Sesame -> "sesame"
  | Recipe.Nuts -> "nuts"
  | Recipe.Meat -> "meat"
  | Recipe.Poultry -> "poultry"
  | Recipe.Soy -> "soy"

let allergen_of_string = function
  | "gluten" -> Recipe.Gluten
  | "dairy" -> Recipe.Dairy
  | "eggs" -> Recipe.Eggs
  | "shellfish" -> Recipe.Shellfish
  | "fish" -> Recipe.Fish
  | "sesame" -> Recipe.Sesame
  | "nuts" -> Recipe.Nuts
  | "meat" -> Recipe.Meat
  | "poultry" -> Recipe.Poultry
  | "soy" -> Recipe.Soy
  | _ -> failwith "Unknown allergen"

let string_of_occasion = function
  | Recipe.Snack -> "snack"
  | Recipe.SideDish -> "side dish"
  | Recipe.Lunch -> "lunch"
  | Recipe.Dinner -> "dinner"
  | Recipe.Dessert -> "dessert"
  | Recipe.Party -> "party"
  | Recipe.Breakfast -> "breakfast"

let occasion_of_string = function
  | "snack" -> Recipe.Snack
  | "side dish" -> Recipe.SideDish
  | "lunch" -> Recipe.Lunch
  | "dinner" -> Recipe.Dinner
  | "dessert" -> Recipe.Dessert
  | "party" -> Recipe.Party
  | "breakfast" -> Recipe.Breakfast
  | _ -> failwith "Unknown occasion"

let list_to_string lst = String.concat "," lst
let string_to_list s = if s = "" then [] else String.split_on_char ',' s

let save_preferences username answers =
  let sql =
    {|
    UPDATE user_preferences
    SET flavor = ?,
        restrictions = ?,
        allergens = ?,
        time = ?,
        serving = ?,
        occasion = ?
    WHERE username = ?;
    |}
  in

  let stmt = Sqlite3.prepare (Lazy.force db) sql in

  ignore
    (Sqlite3.bind stmt 1
       (Sqlite3.Data.TEXT (string_of_flavor (Answers.get_flavor answers))));

  ignore
    (Sqlite3.bind stmt 2
       (Sqlite3.Data.TEXT
          (Answers.get_restrict answers
          |> List.map string_of_restriction
          |> list_to_string)));

  ignore
    (Sqlite3.bind stmt 3
       (Sqlite3.Data.TEXT
          (Answers.get_allergens answers
          |> List.map string_of_allergen
          |> list_to_string)));

  ignore
    (Sqlite3.bind stmt 4
       (Sqlite3.Data.INT (Int64.of_int (Answers.get_time answers))));

  ignore
    (Sqlite3.bind stmt 5
       (Sqlite3.Data.INT (Int64.of_int (Answers.get_serving answers))));

  ignore
    (Sqlite3.bind stmt 6
       (Sqlite3.Data.TEXT
          (Answers.get_occasion answers
          |> List.map string_of_occasion
          |> list_to_string)));

  ignore (Sqlite3.bind stmt 7 (Sqlite3.Data.TEXT username));

  ignore (Sqlite3.step stmt);
  ignore (Sqlite3.finalize stmt)

let delete_user username =
  let delete_saved = "DELETE FROM saved_recipes WHERE username = ?;" in
  let stmt1 = Sqlite3.prepare (Lazy.force db) delete_saved in
  ignore (Sqlite3.bind stmt1 1 (Sqlite3.Data.TEXT username));
  ignore (Sqlite3.step stmt1);
  ignore (Sqlite3.finalize stmt1);

  let delete_user = "DELETE FROM user_preferences WHERE username = ?;" in
  let stmt2 = Sqlite3.prepare (Lazy.force db) delete_user in
  ignore (Sqlite3.bind stmt2 1 (Sqlite3.Data.TEXT username));
  ignore (Sqlite3.step stmt2);
  ignore (Sqlite3.finalize stmt2)

let load_preferences username =
  let sql =
    {|
    SELECT flavor, restrictions, allergens, time, serving, occasion
    FROM user_preferences
    WHERE username = ?;
    |}
  in

  let stmt = Sqlite3.prepare (Lazy.force db) sql in

  ignore (Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT username));

  let result =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW -> (
        match
          ( Sqlite3.column stmt 0,
            Sqlite3.column stmt 1,
            Sqlite3.column stmt 2,
            Sqlite3.column stmt 3,
            Sqlite3.column stmt 4,
            Sqlite3.column stmt 5 )
        with
        | ( Sqlite3.Data.TEXT flavor,
            Sqlite3.Data.TEXT restrictions,
            Sqlite3.Data.TEXT allergens,
            Sqlite3.Data.INT time,
            Sqlite3.Data.INT serving,
            Sqlite3.Data.TEXT occasion ) ->
            Some
              (Answers.make ~flavor:(flavor_of_string flavor)
                 ~restrict:
                   (string_to_list restrictions
                   |> List.map restriction_of_string)
                 ~allergens:
                   (string_to_list allergens |> List.map allergen_of_string)
                 ~time:(Int64.to_int time) ~serving:(Int64.to_int serving)
                 ~occasion:
                   (string_to_list occasion |> List.map occasion_of_string))
        | _ -> None)
    | _ -> None
  in

  ignore (Sqlite3.finalize stmt);
  result

let save_recipe username recipe_name =
  let sql =
    "INSERT OR IGNORE INTO saved_recipes (username, recipe_name) VALUES (?, ?);"
  in
  let stmt = Sqlite3.prepare (Lazy.force db) sql in
  ignore (Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT username));
  ignore (Sqlite3.bind stmt 2 (Sqlite3.Data.TEXT recipe_name));
  ignore (Sqlite3.step stmt);
  ignore (Sqlite3.finalize stmt)

let remove_saved_recipe username recipe_name =
  let sql =
    "DELETE FROM saved_recipes WHERE username = ? AND recipe_name = ?;"
  in
  let stmt = Sqlite3.prepare (Lazy.force db) sql in
  ignore (Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT username));
  ignore (Sqlite3.bind stmt 2 (Sqlite3.Data.TEXT recipe_name));
  ignore (Sqlite3.step stmt);
  ignore (Sqlite3.finalize stmt)

let load_saved_recipes username =
  let sql = "SELECT recipe_name FROM saved_recipes WHERE username = ?;" in
  let stmt = Sqlite3.prepare (Lazy.force db) sql in
  ignore (Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT username));

  let rec loop acc =
    match Sqlite3.step stmt with
    | Sqlite3.Rc.ROW -> (
        match Sqlite3.column stmt 0 with
        | Sqlite3.Data.TEXT name -> loop (name :: acc)
        | _ -> loop acc)
    | _ -> List.rev acc
  in

  let result = loop [] in
  ignore (Sqlite3.finalize stmt);
  result
