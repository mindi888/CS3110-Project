let site_name url =
  (* moved unchanged from web/main.ml *)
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

(* Number-to-text part, moved unchanged from web/main.ml (was format_amount). *)
let amount_text x =
  if x <= 0. then ""
  else
    let whole = int_of_float x in
    let rem = x -. float_of_int whole in
    let fractions =
      [
        (0., "");
        (0.0625, "1/16");
        (0.125, "1/8");
        (0.25, "1/4");
        (1. /. 3., "1/3");
        (0.375, "3/8");
        (0.5, "1/2");
        (0.625, "5/8");
        (2. /. 3., "2/3");
        (0.75, "3/4");
        (0.875, "7/8");
        (1., "+1");
      ]
    in
    match
      List.find_opt (fun (v, _) -> Float.abs (rem -. v) < 0.03) fractions
    with
    | Some (_, "+1") -> string_of_int (whole + 1)
    | Some (_, "") when whole > 0 -> string_of_int whole
    | Some (_, frac) when frac <> "" ->
        if whole = 0 then frac else string_of_int whole ^ " " ^ frac
    | _ -> Printf.sprintf "%.2g" x

let format_amount (ing : Recipe.ingredient) s =
  let scaled = Recipe.scale ing s in
  let amount =
    if scaled.unit = "Oz" || scaled.unit = "lbs" then
      Printf.sprintf "%g" scaled.amount
    else amount_text scaled.amount
  in
  String.trim (amount ^ " " ^ scaled.unit)

let ingredient_groups r n =
  let ratio = float_of_int n /. float_of_int (max 1 (Recipe.servings r)) in
  let line (ing : Recipe.ingredient) = (format_amount ing ratio, ing.item) in
  List.map
    (fun (title, items) -> (title, List.map line items))
    (Recipe.get_ing r)

let exclusive_labels = [ "None of these"; "Doesn't matter" ]

let toggle_choice current label =
  if List.mem label exclusive_labels then [ label ]
  else
    let others =
      List.filter (fun l -> not (List.mem l exclusive_labels)) current
    in
    if List.mem label others then List.filter (fun l -> l <> label) others
    else others @ [ label ]
