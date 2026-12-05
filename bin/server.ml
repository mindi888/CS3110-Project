open Recipebook

let cors handler request =
  if Dream.method_ request = `OPTIONS then
    Dream.respond ~status:`OK
      ~headers:
        [
          ("Access-Control-Allow-Origin", "*");
          ("Access-Control-Allow-Methods", "GET, POST, DELETE, OPTIONS");
          ("Access-Control-Allow-Headers", "Content-Type");
        ]
      ""
  else
    Lwt.bind (handler request) (fun response ->
        Dream.add_header response "Access-Control-Allow-Origin" "*";
        Dream.add_header response "Access-Control-Allow-Methods"
          "GET, POST, DELETE, OPTIONS";
        Dream.add_header response "Access-Control-Allow-Headers" "Content-Type";
        Lwt.return response)

let label_for options value =
  match List.find_opt (fun (_, v) -> v = value) options with
  | Some (label, _) -> label
  | None -> ""

let labels_for_multi options values =
  if values = [] then
    match List.find_opt (fun (_, v) -> v = []) options with
    | Some (label, _) -> [ label ]
    | None -> []
  else
    List.filter_map
      (fun (label, option_values) ->
        if
          option_values <> []
          && List.exists (fun value -> List.mem value values) option_values
        then Some label
        else None)
      options

let () =
  Database.create_tables ();

  Dream.run @@ Dream.logger @@ cors
  @@ Dream.router
       [
         (* Test route *)
         Dream.get "/" (fun _ ->
             Dream.json {|{"message":"Backend is running"}|});
         (* Create/find a username *)
         Dream.post "/user/:username" (fun request ->
             let username = Dream.param request "username" in
             Database.get_or_create_user username;
             Dream.json
               (Printf.sprintf {|{"username":"%s","status":"ok"}|} username));
         (* Delete account *)
         Dream.delete "/user/:username" (fun request ->
             let username = Dream.param request "username" in
             Database.delete_user username;
             Dream.json {|{"status":"deleted"}|});
         (* Save this user's preferences *)
         Dream.post "/preferences/:username" (fun request ->
             Lwt.bind (Dream.body request) (fun body ->
                 let json = Yojson.Basic.from_string body in

                 let selections =
                   Yojson.Basic.Util.to_list json
                   |> List.map (fun selection ->
                       Yojson.Basic.Util.to_list selection
                       |> List.map Yojson.Basic.Util.to_string)
                 in

                 let answers =
                   Questions.selections_to_answers
                     (List.mapi
                        (fun i q -> (q, List.nth selections i))
                        Questions.questions)
                 in

                 let username = Dream.param request "username" in
                 Database.get_or_create_user username;
                 Database.save_preferences username answers;

                 Dream.json {|{"status":"saved"}|}));
         (* Load this user's preferences *)
         Dream.get "/preferences/:username" (fun request ->
             let username = Dream.param request "username" in

             match Database.load_preferences username with
             | None -> Dream.json {|{"status":"none"}|}
             | Some answers ->
                 let selections =
                   [
                     [
                       label_for Answers.flavor_options
                         (Answers.get_flavor answers);
                     ];
                     labels_for_multi Answers.allergens_options
                       (Answers.get_allergens answers);
                     labels_for_multi Answers.restrict_options
                       (Answers.get_restrict answers);
                     [
                       label_for Answers.time_options (Answers.get_time answers);
                     ];
                     [
                       label_for Answers.serving_options
                         (Answers.get_serving answers);
                     ];
                     labels_for_multi Answers.occasion_options
                       (Answers.get_occasion answers);
                   ]
                 in

                 let json =
                   `List
                     (List.map
                        (fun labels ->
                          `List (List.map (fun s -> `String s) labels))
                        selections)
                   |> Yojson.Basic.to_string
                 in

                 Dream.json json);
         Dream.post "/saved/:username/:recipe" (fun request ->
             let username = Dream.param request "username" in
             let recipe = Dream.param request "recipe" in
             Database.save_recipe username recipe;
             Dream.json {|{"status":"saved"}|});
         Dream.delete "/saved/:username/:recipe" (fun request ->
             let username = Dream.param request "username" in
             let recipe = Dream.param request "recipe" in
             Database.remove_saved_recipe username recipe;
             Dream.json {|{"status":"removed"}|});
         Dream.get "/saved/:username" (fun request ->
             let username = Dream.param request "username" in
             let names = Database.load_saved_recipes username in
             let json =
               `List (List.map (fun s -> `String s) names)
               |> Yojson.Basic.to_string
             in
             Dream.json json);
       ]
