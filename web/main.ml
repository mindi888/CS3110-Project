(* Browser frontend for Dishcovery, compiled to JavaScript with js_of_ocaml. The
   static layout is in public/index.template.html; this file fills in the parts
   that depend on data (questions, answer cards, recipe cards, the saved recipes
   page, the recipe page) and handles clicks.

   All the recipe logic comes from the recipebook library (Questions, Answers,
   Scoring, Recipe), the same modules the terminal version uses. *)

open Js_of_ocaml
open Recipebook

(* ------------------------------------------------------------------ *)
(* DOM helpers                                                         *)
(* ------------------------------------------------------------------ *)

let doc = Dom_html.document

(** [by_id id] is the element with HTML id [id]. Raises: [Failure] if the page
    has no such element. *)
let by_id id =
  Js.Opt.get
    (doc##getElementById (Js.string id))
    (fun () -> failwith ("missing element #" ^ id))

let set_text e s = e##.textContent := Js.some (Js.string s)
let set_html e s = e##.innerHTML := Js.string s
let clear e = set_html e ""
let set_attr e k v = e##setAttribute (Js.string k) (Js.string v)
let remove_attr e k = e##removeAttribute (Js.string k)
let show e = remove_attr e "hidden"
let hide e = set_attr e "hidden" ""

let user_nav_items () =
  Dom.list_of_nodeList (doc##querySelectorAll (Js.string ".user-nav"))

let show_user_nav () = List.iter show (user_nav_items ())
let hide_user_nav () = List.iter hide (user_nav_items ())

let set_disabled e b =
  if b then set_attr e "disabled" "" else remove_attr e "disabled"

(** [el ?cls ?text ?html tag children] is a new [tag] element with class [cls],
    text [text] (or raw HTML [html]), and child elements [children]. *)
let el ?(cls = "") ?text ?html tag children =
  let e = doc##createElement (Js.string tag) in
  if cls <> "" then e##.className := Js.string cls;
  Option.iter (set_text e) text;
  Option.iter (set_html e) html;
  List.iter (Dom.appendChild e) children;
  e

let on_click e f =
  e##.onclick :=
    Dom_html.handler (fun _ ->
        f ();
        Js._false)

let scroll_top () =
  ignore
    (Js.Unsafe.meth_call Dom_html.window "scrollTo"
       [| Js.Unsafe.inject 0; Js.Unsafe.inject 0 |])

let pad2 n = Printf.sprintf "%02d" n

let rec take n = function
  | x :: xs when n > 0 -> x :: take (n - 1) xs
  | _ -> []

(* ------------------------------------------------------------------ *)
(* Icons and art placeholders                                          *)
(* ------------------------------------------------------------------ *)

let arrow_svg =
  {|<svg viewBox="0 0 20 20" aria-hidden="true"><path d="M3 10h13M11 5l5 5-5 5" fill="none" stroke="currentColor" stroke-linecap="round" stroke-linejoin="round" stroke-width="1.8"/></svg>|}

let heart_svg filled =
  Printf.sprintf
    {|<svg viewBox="0 0 24 24" aria-hidden="true"><path d="M20.8 5.7c-2-2.1-5.3-2.1-7.3 0L12 7.3l-1.5-1.6a5 5 0 0 0-7.3 0c-2 2.2-2 5.6 0 7.7L12 22l8.8-8.6c2-2.1 2-5.5 0-7.7Z" fill="%s" stroke="currentColor" stroke-width="1.6"/></svg>|}
    (if filled then "currentColor" else "none")

let sprig_svg =
  {|<svg class="placeholder-sprig" viewBox="0 0 90 70" aria-hidden="true"><path d="M15 57c14-4 27-15 36-34M33 44c-1-10-5-16-11-20M42 35c9-1 15-5 20-11M24 51c-8 1-13 4-17 9" fill="none" stroke="currentColor" stroke-dasharray="3 5" stroke-linecap="round"/></svg>|}

(** [art_slot ?small label] is a dashed placeholder box where a picture will go.
    [small] (default [true]) is the compact version used on cards. *)
let art_slot ?(small = true) label =
  let frame =
    el
      ~cls:
        ("illustration-frame"
        ^ if small then " illustration-frame--small" else "")
      ~html:sprig_svg "div" []
  in
  set_attr frame "aria-label" label;
  Dom.appendChild frame (el ~text:label "span" []);
  frame

(* ------------------------------------------------------------------ *)
(* Data                                                                *)
(* ------------------------------------------------------------------ *)

(* Recipe_data is generated at build time from data/*.json (see web/dune). *)
let recipe_json = List.map Yojson.Basic.from_string Recipe_data.all
let recipes = List.map Recipe.create recipe_json

(** [json_field key] pairs each recipe name with the string [key] field of its
    JSON file, skipping recipes without one. [Recipe] does not read these
    display-only fields, so the frontend takes them from the JSON directly. *)
let json_field key =
  let field name j =
    match Yojson.Basic.Util.member name j with
    | `String s when String.trim s <> "" -> Some (String.trim s)
    | _ -> None
  in
  List.filter_map
    (fun j ->
      match (field "name" j, field key j) with
      | Some n, Some s -> Some (n, s)
      | _ -> None)
    recipe_json

(* "source": a URL, or a note like "Jennifer's Personal Recipe". *)
let sources = json_field "source"

(* "image": a path relative to the site, e.g. "images/padThai.jpg", for a file
   in public/images/. Recipes without one show an empty picture spot. *)
let images = json_field "image"

(** [recipe_art ?small r] is [r]'s photo, or an empty picture spot if [r] has no
    "image" field or the file fails to load. *)
let recipe_art ?(small = true) r =
  let name = Recipe.get_name r in
  match List.assoc_opt name images with
  | None -> art_slot ~small "Recipe image spot"
  | Some src ->
      let img = el ~cls:"recipe-photo" "img" [] in
      set_attr img "src" src;
      set_attr img "alt" name;
      ignore
        (Dom_html.addEventListener img
           (Dom_html.Event.make "error")
           (Dom_html.handler (fun _ ->
                Js.Opt.iter img##.parentNode (fun parent ->
                    Dom.replaceChild parent
                      (art_slot ~small "Recipe image spot")
                      img);
                Js._false))
           Js._false);
      img

(** [site_name url] is the website in [url] without "https://" or "www.", e.g.
    ["tasty.co"] for ["https://tasty.co/recipe/bread"]. *)
let site_name url =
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

(** [render_source box name] shows where recipe [name] came from in [box]: a
    link for a URL, plain text otherwise. *)
let render_source box name =
  clear box;
  match List.assoc_opt name sources with
  | None -> set_text box "unknown"
  | Some s when String.starts_with ~prefix:"http" s ->
      let a = el ~text:(site_name s ^ " ↗") "a" [] in
      set_attr a "href" s;
      set_attr a "target" "_blank";
      set_attr a "rel" "noopener noreferrer";
      Dom.appendChild box a
  | Some s -> set_text box s

(* Labels that mean "none of the above" on a multi-select question. Picking one
   clears the others, and picking anything else clears it. *)
let exclusive_labels = [ "None of these"; "Doesn't matter" ]

(** [label_for options v] is the label paired with value [v] in one of the
    [Answers] options tables, e.g. ["Vegan"] for [[Recipe.Vegan]] in
    [Answers.restrict_options]. *)
let label_for options v =
  List.find_map (fun (label, x) -> if x = v then Some label else None) options
  |> Option.value ~default:""

(** [tags r] is the short labels shown on [r]'s card: its flavor, the dietary
    rules it meets, and "Quick" if it takes 30 minutes or less. Labels come from
    [Answers], so they match the questionnaire. *)
let tags r =
  label_for Answers.flavor_options (Some (Recipe.get_flavor r))
  :: List.map
       (fun x -> label_for Answers.restrict_options [ x ])
       (Recipe.get_restrict r)
  @ if Recipe.cook_time r <= 30 then [ "Quick" ] else []

let tag_list labels =
  el ~cls:"tag-list" "div" (List.map (fun t -> el ~text:t "span" []) labels)

(** [format_amount x] writes [x] the way a recipe would, e.g. [1.5] is ["1½"]
    and [0.625] is ["⅝"]. Amounts that are not close to an eighth or a third
    fall back to two significant digits. *)
let format_amount x =
  if x <= 0. then ""
  else
    let whole = int_of_float x in
    let rem = x -. float_of_int whole in
    let fractions =
      [
        (0., "");
        (0.125, "⅛");
        (0.25, "¼");
        (1. /. 3., "⅓");
        (0.375, "⅜");
        (0.5, "½");
        (0.625, "⅝");
        (2. /. 3., "⅔");
        (0.75, "¾");
        (0.875, "⅞");
        (1., "+1");
      ]
    in
    match
      List.find_opt (fun (v, _) -> Float.abs (rem -. v) < 0.03) fractions
    with
    | Some (_, "+1") -> string_of_int (whole + 1)
    | Some (_, "") when whole > 0 -> string_of_int whole
    | Some (_, glyph) when glyph <> "" ->
        if whole = 0 then glyph else string_of_int whole ^ glyph
    | _ -> Printf.sprintf "%.2g" x

(* ------------------------------------------------------------------ *)
(* Saved recipes (browser localStorage)                                *)
(* TODO(Claire): placeholder so the heart button works. Move this into  *)
(* the save module once it supports saved recipes.                     *)
(* ------------------------------------------------------------------ *)

let current_username = ref None

let saved_key () =
  match !current_username with
  | Some username -> Js.string ("dishcovery.saved." ^ username)
  | None -> Js.string "dishcovery.saved.guest"

let storage () = Js.Optdef.to_option Dom_html.window##.localStorage

let delete_saved_recipes username =
  match storage () with
  | None -> ()
  | Some s -> s##removeItem (Js.string ("dishcovery.saved." ^ username))

let saved_names () =
  match storage () with
  | None -> []
  | Some s -> (
      match Js.Opt.to_option (s##getItem (saved_key ())) with
      | None -> []
      | Some v ->
          String.split_on_char '\n' (Js.to_string v)
          |> List.filter (fun n -> n <> ""))

let is_saved name = List.mem name (saved_names ())

let toggle_saved name =
  let names = saved_names () in
  let updated =
    if List.mem name names then List.filter (fun n -> n <> name) names
    else names @ [ name ]
  in
  Option.iter
    (fun s ->
      s##setItem (saved_key ()) (Js.string (String.concat "\n" updated)))
    (storage ());
  set_text (by_id "saved-count") (pad2 (List.length updated))

(** [saved_recipes ()] is the saved recipes, oldest first. Names that no longer
    match a recipe in data/ are skipped. *)
let saved_recipes () =
  List.filter_map
    (fun name -> List.find_opt (fun r -> Recipe.get_name r = name) recipes)
    (saved_names ())

let update_login_button () =
  match !current_username with
  | None -> show (by_id "login-button")
  | Some _ -> hide (by_id "login-button")

(* ------------------------------------------------------------------ *)
(* State                                                               *)
(* ------------------------------------------------------------------ *)

let questions = Array.of_list Questions.questions
let n_questions = Array.length questions

(* selections.(i) is the labels picked so far for question i. *)
let selections = Array.make n_questions []
let step = ref 0
let chosen_servings = ref 1
let current_recipe = ref None
let servings = ref 1

(* Which list the open recipe came from, so "Back" returns there. *)
type origin =
  | From_results
  | From_saved

let detail_origin = ref From_results

let selections_json () =
  Array.to_list selections
  |> List.map (fun labels -> `List (List.map (fun s -> `String s) labels))
  |> fun x -> `List x |> Yojson.Basic.to_string

let save_preferences () =
  match !current_username with
  | None -> Dom_html.window##alert (Js.string "Please log in first.")
  | Some username ->
      let xhr = XmlHttpRequest.create () in

      xhr##.onreadystatechange :=
        Js.wrap_callback (fun () ->
            if xhr##.readyState = XmlHttpRequest.DONE then
              begin if xhr##.status >= 200 && xhr##.status < 300 then begin
                set_text (by_id "save-preferences") "PREFERENCES SAVED ✓";

                show (by_id "use-saved-preferences")
              end
              else
                Dom_html.window##alert (Js.string "Could not save preferences.")
              end);

      xhr##_open (Js.string "POST")
        (Js.string ("http://localhost:8080/preferences/" ^ username))
        Js._true;

      xhr##setRequestHeader (Js.string "Content-Type")
        (Js.string "application/json");

      xhr##send (Js.some (Js.string (selections_json ())))

(* ------------------------------------------------------------------ *)
(* Screens                                                             *)
(* ------------------------------------------------------------------ *)

let go screen =
  List.iter
    (fun s ->
      let e = by_id ("screen-" ^ s) in
      if s = screen then show e else hide e)
    [ "login"; "welcome"; "questions"; "results"; "saved"; "detail" ];
  (if screen = "welcome" then show else hide) (by_id "header-note");
  if screen = "login" then hide (by_id "login-button")
  else update_login_button ();
  scroll_top ()

let update_saved_preferences_button username =
  let xhr = XmlHttpRequest.create () in

  xhr##.onreadystatechange :=
    Js.wrap_callback (fun () ->
        if xhr##.readyState = XmlHttpRequest.DONE then
          begin if xhr##.status >= 200 && xhr##.status < 300 then begin
            let body =
              match Js.Opt.to_option xhr##.responseText with
              | Some text -> Js.to_string text
              | None -> ""
            in

            let json = Yojson.Basic.from_string body in

            match json with
            | `Assoc [ ("status", `String "none") ] ->
                hide (by_id "use-saved-preferences")
            | `List _ -> show (by_id "use-saved-preferences")
            | _ -> hide (by_id "use-saved-preferences")
          end
          else hide (by_id "use-saved-preferences")
          end);

  xhr##_open (Js.string "GET")
    (Js.string ("http://localhost:8080/preferences/" ^ username))
    Js._true;

  xhr##send Js.null

let submit_username () =
  let input = Js.Unsafe.coerce (by_id "username-input") in
  let username = String.trim (Js.to_string input##.value) in

  if username = "" then
    set_text (by_id "username-error") "Please enter a username."
  else begin
    let xhr = XmlHttpRequest.create () in

    xhr##.onreadystatechange :=
      Js.wrap_callback (fun () ->
          if xhr##.readyState = XmlHttpRequest.DONE then
            begin if xhr##.status >= 200 && xhr##.status < 300 then begin
              current_username := Some username;
              update_login_button ();

              set_text (by_id "saved-count")
                (pad2 (List.length (saved_names ())));

              set_text (by_id "username-error") "";

              set_text (by_id "username-display")
                ("USER_" ^ String.uppercase_ascii username);

              update_saved_preferences_button username;
              show_user_nav ();
              go "welcome"
            end
            else
              set_text (by_id "username-error") "Could not connect to server."
            end);

    xhr##_open (Js.string "POST")
      (Js.string ("http://localhost:8080/user/" ^ username))
      Js._true;

    xhr##send Js.null
  end

let logout () =
  current_username := None;
  let input = Js.Unsafe.coerce (by_id "username-input") in
  input##.value := Js.string "";

  set_text (by_id "username-display") "";
  set_text (by_id "saved-count") "00";

  hide (by_id "use-saved-preferences");

  Array.fill selections 0 n_questions [];
  step := 0;

  hide_user_nav ();
  go "login"

let delete_account () =
  match !current_username with
  | None -> ()
  | Some username ->
      if
        Js.to_bool
          (Dom_html.window##confirm
             (Js.string
                "Are you sure you want to delete your account and saved \
                 preferences?"))
      then begin
        let xhr = XmlHttpRequest.create () in

        xhr##.onreadystatechange :=
          Js.wrap_callback (fun () ->
              if xhr##.readyState = XmlHttpRequest.DONE then
                if xhr##.status >= 200 && xhr##.status < 300 then begin
                  delete_saved_recipes username;
                  logout ()
                end
                else
                  Dom_html.window##alert (Js.string "Could not delete account."));

        xhr##_open (Js.string "DELETE")
          (Js.string ("http://localhost:8080/user/" ^ username))
          Js._true;

        xhr##send Js.null
      end

let continue_as_guest () =
  current_username := None;
  update_login_button ();
  set_text (by_id "username-display") "";
  hide_user_nav ();
  hide (by_id "use-saved-preferences");
  go "welcome"

(* ---------- Questions ---------- *)

let grid_class n =
  if n <= 3 then "answer-grid answer-grid--3"
  else if n = 4 then "answer-grid"
  else "answer-grid answer-grid--many"

let rec render_question () =
  let q = questions.(!step) in
  let picked = selections.(!step) in
  set_text (by_id "q-progress")
    (Printf.sprintf "INPUT_%s / %s" (pad2 (!step + 1)) (pad2 n_questions));
  let dots = by_id "q-dots" in
  clear dots;
  for i = 0 to n_questions - 1 do
    Dom.appendChild dots
      (el ~cls:(if i <= !step then "active" else "") "span" [])
  done;
  set_attr dots "aria-label"
    (Printf.sprintf "Question %d of %d" (!step + 1) n_questions);
  set_text (by_id "q-title") (Questions.get_prompt q);
  set_text (by_id "q-image-label") (Printf.sprintf "Image spot %d" (!step + 1));
  let choices = Questions.get_choices q in
  let grid = by_id "q-options" in
  clear grid;
  grid##.className := Js.string (grid_class (List.length choices));
  List.iteri
    (fun i label ->
      let is_picked = List.mem label picked in
      let card =
        el
          ~cls:("answer-card" ^ if is_picked then " selected" else "")
          "button"
          [
            el ~cls:"answer-letter" ~text:(pad2 (i + 1)) "span" [];
            el ~cls:"answer-text" "span" [ el ~text:label "strong" [] ];
            el ~cls:"answer-check"
              ~text:(if is_picked then "✓" else "")
              "span" [];
          ]
      in
      set_attr card "type" "button";
      set_attr card "aria-pressed" (string_of_bool is_picked);
      on_click card (fun () -> select label);
      Dom.appendChild grid card)
    choices;
  let next = by_id "q-next" in
  set_disabled next (picked = []);
  set_html next
    ((if !step = n_questions - 1 then "COMPILE RESULTS " else "NEXT INPUT ")
    ^ arrow_svg)

(** [select label] records a click on answer [label] for the current question.
    Single-choice questions replace the answer; multi-choice ones toggle it. *)
and select label =
  let current = selections.(!step) in
  selections.(!step) <-
    (match Questions.get_style questions.(!step) with
    | Questions.Checkboxes ->
        if List.mem label exclusive_labels then [ label ]
        else
          let others =
            List.filter (fun l -> not (List.mem l exclusive_labels)) current
          in
          if List.mem label others then List.filter (fun l -> l <> label) others
          else others @ [ label ]
    | Questions.Buttons | Questions.Dropdown -> [ label ]);
  render_question ()

let start_questions ~reset =
  if reset then Array.fill selections 0 n_questions [];
  step := 0;
  render_question ();
  go "questions"

(* ---------- Recipe detail ---------- *)

let render_ingredients r =
  let ratio =
    float_of_int !servings /. float_of_int (max 1 (Recipe.servings r))
  in
  set_text (by_id "servings-count") (string_of_int !servings);
  set_text (by_id "detail-servings") (string_of_int !servings);
  let box = by_id "detail-ingredients" in
  clear box;
  List.iter
    (fun (title, items) ->
      let row (ing : Recipe.ingredient) =
        let amount =
          String.trim (format_amount (ing.amount *. ratio) ^ " " ^ ing.unit)
        in
        el "li" [ el ~text:amount "span" []; el ~text:ing.item "p" [] ]
      in
      Dom.appendChild box
        (el ~cls:"ingredient-group" "div"
           [ el ~text:title "h3" []; el "ul" (List.map row items) ]))
    (Recipe.get_ing r)

let render_save_button r =
  let b = by_id "save" in
  match !current_username with
  | None -> hide b
  | Some _ ->
      show b;
      let saved = is_saved (Recipe.get_name r) in
      b##.className := Js.string ("save-button" ^ if saved then " saved" else "");
      set_html b
        (heart_svg saved ^ if saved then " RECIPE SAVED" else " SAVE RECIPE")

(** [open_recipe ~from ~serves r] shows the page for recipe [r], with
    ingredients scaled to [serves] servings. [from] is the list to go back to.
*)
let open_recipe ~from ~serves r =
  current_recipe := Some r;
  detail_origin := from;
  servings := serves;
  set_text
    (by_id "detail-back-label")
    (match from with
    | From_results -> "Back to your recipes"
    | From_saved -> "Back to saved");
  set_text (by_id "detail-name") (Recipe.get_name r);
  set_text (by_id "detail-time") (string_of_int (Recipe.cook_time r));
  render_source (by_id "detail-source") (Recipe.get_name r);
  let art = by_id "detail-art" in
  clear art;
  Dom.appendChild art (recipe_art ~small:false r);
  let tag_box = by_id "detail-tags" in
  clear tag_box;
  List.iter (fun t -> Dom.appendChild tag_box (el ~text:t "span" [])) (tags r);
  render_ingredients r;
  let steps = by_id "detail-directions" in
  clear steps;
  List.iteri
    (fun i d ->
      Dom.appendChild steps
        (el "li"
           [ el ~text:(string_of_int (i + 1)) "span" []; el ~text:d "p" [] ]))
    (Recipe.get_directions r);
  render_save_button r;
  go "detail"

(* ---------- Recipe cards (results and saved pages) ---------- *)

let card_colors = [| "terracotta"; "sage"; "honey" |]

let text_button ?(cls = "") ?(arrow = false) label f =
  let b =
    el ~cls ~html:(if arrow then label ^ " " ^ arrow_svg else "") "button" []
  in
  if not arrow then set_text b label;
  set_attr b "type" "button";
  on_click b f;
  b

(** [recipe_card i r ~why_title ~why_text ~actions] is the card for [r] in
    position [i] of a list, with a short note and the given buttons. *)
let recipe_card i r ~why_title ~why_text ~actions =
  el
    ~cls:("recipe-card recipe-card--" ^ card_colors.(i mod 3))
    "article"
    [
      el ~cls:"card-number" ~text:(pad2 (i + 1)) "span" [];
      el ~cls:"recipe-thumb" "div" [ recipe_art r ];
      el ~cls:"recipe-card-body" "div"
        [
          tag_list (take 2 (tags r));
          el ~text:(Recipe.get_name r) "h2" [];
          el ~cls:"card-meta" "div"
            [
              el ~text:(Printf.sprintf "%d min" (Recipe.cook_time r)) "span" [];
              el "i" [];
              el
                ~text:(Printf.sprintf "Serves %d" (Recipe.servings r))
                "span" [];
            ];
          el ~cls:"why" "div"
            [ el ~text:why_title "strong" []; el ~text:why_text "p" [] ];
          actions;
        ];
    ]

(* ---------- Results ---------- *)

let show_results () =
  Array.iteri
    (fun i xs ->
      Console.console##log
        (Js.string
           (Printf.sprintf "QUESTION %d: [%s]" i (String.concat ", " xs))))
    selections;
  let answers =
    Questions.selections_to_answers
      (List.mapi (fun i q -> (q, selections.(i))) Questions.questions)
  in
  chosen_servings := Answers.get_serving answers;
  let weights = Scoring.init_weights 1 1 1 in
  let top =
    take 3 (Scoring.rank weights answers (Scoring.filter answers recipes))
  in
  (match top with
  | [] ->
      show (by_id "results-empty");
      hide (by_id "results-list")
  | _ ->
      hide (by_id "results-empty");
      show (by_id "results-list");
      set_text (by_id "results-count") (string_of_int (List.length top));
      let grid = by_id "recipe-grid" in
      clear grid;
      List.iteri
        (fun i scored ->
          let r = Scoring.get_recipe scored in
          Dom.appendChild grid
            (recipe_card i r ~why_title:"(* why this matched *)"
               ~why_text:(Scoring.explain_score scored)
               ~actions:
                 (text_button ~arrow:true "OPEN DISHCOVERY.ML" (fun () ->
                      open_recipe ~from:From_results ~serves:!chosen_servings r))))
        top);
  (match !current_username with
  | None -> hide (by_id "save-preferences")
  | Some _ -> show (by_id "save-preferences"));
  go "results"

(* ---------- Saved recipes ---------- *)

let rec show_saved () =
  let saved = saved_recipes () in
  let n = List.length saved in
  set_text (by_id "saved-summary")
    (Printf.sprintf "%d %s stored" n (if n = 1 then "value" else "values"));
  (match saved with
  | [] ->
      show (by_id "saved-empty");
      hide (by_id "saved-list");
      hide (by_id "saved-find-new")
  | _ ->
      hide (by_id "saved-empty");
      show (by_id "saved-list");
      show (by_id "saved-find-new");
      let grid = by_id "saved-grid" in
      clear grid;
      List.iteri
        (fun i r ->
          let why =
            Printf.sprintf "%s. Ready in %d minutes."
              (String.concat ", " (take 2 (tags r)))
              (Recipe.cook_time r)
          in
          let actions =
            el ~cls:"saved-card-actions" "div"
              [
                text_button ~arrow:true "OPEN DISHCOVERY.ML" (fun () ->
                    open_recipe ~from:From_saved ~serves:(Recipe.servings r) r);
                text_button ~cls:"remove-saved" "REMOVE" (fun () ->
                    toggle_saved (Recipe.get_name r);
                    show_saved ());
              ]
          in
          Dom.appendChild grid
            (recipe_card i r ~why_title:"(* saved for later *)" ~why_text:why
               ~actions))
        saved);
  go "saved"

let use_saved_preferences () =
  match !current_username with
  | None -> ()
  | Some username ->
      let xhr = XmlHttpRequest.create () in

      xhr##.onreadystatechange :=
        Js.wrap_callback (fun () ->
            if xhr##.readyState = XmlHttpRequest.DONE then
              begin if xhr##.status >= 200 && xhr##.status < 300 then begin
                let body =
                  match Js.Opt.to_option xhr##.responseText with
                  | Some text -> Js.to_string text
                  | None -> ""
                in
                let json = Yojson.Basic.from_string body in

                match json with
                | `Assoc [ ("status", `String "none") ] ->
                    Dom_html.window##alert
                      (Js.string "You do not have any saved preferences yet.")
                | `List saved ->
                    let loaded =
                      saved
                      |> List.map (function
                        | `List labels ->
                            List.map Yojson.Basic.Util.to_string labels
                        | _ -> [])
                      |> Array.of_list
                    in

                    if Array.length loaded = Array.length selections then begin
                      Array.iteri
                        (fun i labels -> selections.(i) <- labels)
                        loaded;

                      show_results ()
                    end
                    else
                      Dom_html.window##alert
                        (Js.string "Saved preferences could not be loaded.")
                | _ ->
                    Dom_html.window##alert
                      (Js.string "Saved preferences could not be loaded.")
              end
              else
                Dom_html.window##alert
                  (Js.string "Could not connect to saved preferences.")
              end);

      xhr##_open (Js.string "GET")
        (Js.string ("http://localhost:8080/preferences/" ^ username))
        Js._true;

      xhr##send Js.null
(* ------------------------------------------------------------------ *)
(* Wiring                                                              *)
(* ------------------------------------------------------------------ *)

let () =
  hide_user_nav ();
  on_click (by_id "username-continue") submit_username;
  on_click (by_id "logout") logout;
  on_click (by_id "delete-account") delete_account;
  on_click (by_id "save-preferences") save_preferences;
  on_click (by_id "use-saved-preferences") use_saved_preferences;
  set_text (by_id "saved-count") (pad2 (List.length (saved_recipes ())));
  on_click (by_id "home") (fun () -> go "welcome");
  on_click (by_id "nav-saved") show_saved;
  on_click (by_id "start") (fun () -> start_questions ~reset:true);
  on_click (by_id "q-back") (fun () ->
      if !step = 0 then go "welcome"
      else begin
        decr step;
        render_question ()
      end);
  on_click (by_id "q-next") (fun () ->
      if selections.(!step) <> [] then
        if !step = n_questions - 1 then show_results ()
        else begin
          incr step;
          render_question ();
          scroll_top ()
        end);
  on_click (by_id "edit-answers") (fun () -> start_questions ~reset:false);
  on_click (by_id "empty-edit") (fun () -> start_questions ~reset:false);
  on_click (by_id "saved-find-new") (fun () -> start_questions ~reset:true);
  on_click (by_id "saved-empty-find") (fun () -> start_questions ~reset:true);
  on_click (by_id "detail-back") (fun () ->
      match !detail_origin with
      | From_results -> go "results"
      | From_saved -> show_saved ());
  let with_recipe f () = Option.iter f !current_recipe in
  on_click (by_id "servings-down")
    (with_recipe (fun r ->
         servings := max 1 (!servings - 1);
         render_ingredients r));
  on_click (by_id "servings-up")
    (with_recipe (fun r ->
         incr servings;
         render_ingredients r));
  on_click (by_id "save") (fun () ->
      match (!current_username, !current_recipe) with
      | None, _ ->
          Dom_html.window##alert (Js.string "Enter a username to save recipes.")
      | Some _, Some r ->
          toggle_saved (Recipe.get_name r);
          render_save_button r
      | Some _, None -> ());
  on_click (by_id "use-saved-preferences") use_saved_preferences;
  on_click (by_id "continue-guest") continue_as_guest;
  on_click (by_id "login-button") (fun () ->
      let input = Js.Unsafe.coerce (by_id "username-input") in
      input##.value := Js.string "";
      set_text (by_id "username-error") "";
      go "login")
