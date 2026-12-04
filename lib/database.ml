let db = Sqlite3.db_open "users.db"

let create_tables () =
  let sql =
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
  ignore (Sqlite3.exec db sql)

let user_exists username =
  let sql = "SELECT username FROM user_preferences WHERE username = ?;" in
  let stmt = Sqlite3.prepare db sql in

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
  let stmt = Sqlite3.prepare db sql in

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

  let stmt = Sqlite3.prepare db sql in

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
  let sql = "DELETE FROM user_preferences WHERE username = ?;" in
  let stmt = Sqlite3.prepare db sql in

  ignore (Sqlite3.bind stmt 1 (Sqlite3.Data.TEXT username));
  ignore (Sqlite3.step stmt);
  ignore (Sqlite3.finalize stmt)

let load_preferences username =
  let sql =
    {|
    SELECT flavor, restrictions, allergens, time, serving, occasion
    FROM user_preferences
    WHERE username = ?;
    |}
  in

  let stmt = Sqlite3.prepare db sql in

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
