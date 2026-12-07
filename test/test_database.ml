open OUnit2
open Recipebook

let test_create_user _ =
  let username = "database_test_create_user" in
  Database.delete_user username;

  assert_bool "user should not exist before creation"
    (not (Database.user_exists username));

  Database.create_user username;

  assert_bool "user should exist after creation" (Database.user_exists username);

  Database.delete_user username

let test_get_or_create_user _ =
  let username = "database_test_get_or_create" in
  Database.delete_user username;

  Database.get_or_create_user username;

  assert_bool "get_or_create_user should create missing user"
    (Database.user_exists username);

  Database.delete_user username

let test_delete_user _ =
  let username = "database_test_delete_user" in
  Database.delete_user username;

  Database.create_user username;

  assert_bool "user should exist" (Database.user_exists username);

  Database.delete_user username;

  assert_bool "user should not exist after deletion"
    (not (Database.user_exists username))

let sample_answers =
  Answers.make ~flavor:(Some Recipe.Savory) ~allergens:[ Recipe.Poultry ]
    ~restrict:[ Recipe.Kosher ] ~time:30 ~serving:1 ~occasion:[ Recipe.Dessert ]

let test_no_preferences_initially _ =
  let username = "database_test_no_preferences" in
  Database.delete_user username;

  Database.create_user username;

  assert_equal None (Database.load_preferences username);

  Database.delete_user username

let test_save_and_load_preferences _ =
  let username = "database_test_preferences" in
  Database.delete_user username;

  Database.get_or_create_user username;
  Database.save_preferences username sample_answers;

  match Database.load_preferences username with
  | None -> assert_failure "preferences should have been saved"
  | Some loaded ->
      assert_equal
        (Answers.get_flavor sample_answers)
        (Answers.get_flavor loaded);

      Database.delete_user username

let test_save_recipe _ =
  let username = "database_test_recipe" in
  Database.delete_user username;

  Database.get_or_create_user username;
  Database.save_recipe username "Pad Thai";

  assert_bool "saved recipes should contain Pad Thai"
    (List.mem "Pad Thai" (Database.load_saved_recipes username));

  Database.delete_user username

let test_no_duplicate_saved_recipes _ =
  let username = "database_test_duplicate_recipe" in
  Database.delete_user username;

  Database.get_or_create_user username;

  Database.save_recipe username "Pad Thai";
  Database.save_recipe username "Pad Thai";

  let saved = Database.load_saved_recipes username in

  assert_equal 1
    (List.length (List.filter (fun name -> name = "Pad Thai") saved));

  Database.delete_user username

let test_remove_saved_recipe _ =
  let username = "database_test_remove_recipe" in
  Database.delete_user username;

  Database.get_or_create_user username;
  Database.save_recipe username "Pad Thai";

  Database.remove_saved_recipe username "Pad Thai";

  assert_bool "Pad Thai should be removed"
    (not (List.mem "Pad Thai" (Database.load_saved_recipes username)));

  Database.delete_user username

let test_delete_user_removes_everything _ =
  let username = "database_test_delete_everything" in
  Database.delete_user username;

  Database.get_or_create_user username;
  Database.save_preferences username sample_answers;
  Database.save_recipe username "Pad Thai";

  Database.delete_user username;

  assert_bool "user should be deleted" (not (Database.user_exists username));

  assert_equal None (Database.load_preferences username);

  assert_equal [] (Database.load_saved_recipes username)

let suite =
  "database tests"
  >::: [
         "create user" >:: test_create_user;
         "get or create user" >:: test_get_or_create_user;
         "delete user" >:: test_delete_user;
         "new account has no preferences" >:: test_no_preferences_initially;
         "save and load preferences" >:: test_save_and_load_preferences;
         "save recipe" >:: test_save_recipe;
         "no duplicate recipes" >:: test_no_duplicate_saved_recipes;
         "remove recipe" >:: test_remove_saved_recipe;
         "delete account removes everything"
         >:: test_delete_user_removes_everything;
       ]

let () =
  Database.create_tables ();
  run_test_tt_main suite
