type style =
  | Buttons
  | Checkboxes
  | Dropdown

(* Abstraction function: a record [{prompt; choices; style}] represents a
   question that asks [prompt], offers the labels in [choices] in display order,
   and is shown as [style].

   Representation invariant: [choices] is the list of labels of the matching
   options table in [Answers], so every label has a value to be parsed into. *)
type question = {
  prompt : string;
  choices : string list;
  style : style;
}

let get_prompt q = q.prompt
let get_choices q = q.choices
let get_style q = q.style

(* PRIVATE HELPERS *)

(* [labels options] is the labels in [options], in order. These are the answer
   choices to display. *)
let labels options = List.map (fun (label, _) -> label) options

(* [parse options label] is the value that [label] stands for in [options].
   Raises: [Not_found] if [label] is not in [options]. *)
let parse options label = List.assoc label options

(* [parse_multiple options labels] is the values of all of [labels] in
   [options], joined into one list. A label like "None of these" stands for [[]]
   so it adds nothing. Raises: [Not_found] if a label is not in [options]. *)
let parse_multiple options label = List.concat_map (parse options) label

(* QUESTIONS *)

let flavor_q =
  {
    prompt = "What flavor would you prefer?";
    choices = labels Answers.flavor_options;
    style = Buttons;
  }

let allergens_q =
  {
    prompt = "Do you have any allergies?";
    choices = labels Answers.allergens_options;
    style = Checkboxes;
  }

let restrict_q =
  {
    prompt = "Do you have any dietary restrictions?";
    choices = labels Answers.restrict_options;
    style = Checkboxes;
  }

let time_q =
  {
    prompt = "How much time would you like to spend cooking?";
    choices = labels Answers.time_options;
    style = Buttons;
  }

let serving_q =
  {
    prompt = "How many servings would you like?";
    choices = labels Answers.serving_options;
    style = Dropdown;
  }

let occasion_q =
  {
    prompt = "What occasion are you cooking for?";
    choices = labels Answers.occasion_options;
    style = Checkboxes;
  }

let questions =
  [ flavor_q; allergens_q; restrict_q; time_q; serving_q; occasion_q ]

(* [to_answers ~flavor ~allergens ~restrict ~time ~serving ~occasion] is the
   answers built from the selected labels. Raises: [Not_found] if a label is not
   one of the choices of its question, and [Invalid_argument] if the time or
   serving is less than 1 (from [Answers.make]). *)
let to_answers ~flavor ~allergens ~restrict ~time ~serving ~occasion =
  Answers.make
    ~flavor:(parse Answers.flavor_options flavor)
    ~allergens:(parse_multiple Answers.allergens_options allergens)
    ~restrict:(parse_multiple Answers.restrict_options restrict)
    ~time:(parse Answers.time_options time)
    ~serving:(parse Answers.serving_options serving)
    ~occasion:(parse_multiple Answers.occasion_options occasion)

(** [selections_to_answers sel] is the answers built from the labels the user
    picked, where [sel] pairs each question with its selected labels: exactly
    one for [Buttons] and [Dropdown], any number for [Checkboxes]. Requires:
    every question in [questions] is in [sel], and every label is one of that
    question's [get_choices]. Raises: [Not_found] if a question is missing from
    [sel], and [Invalid_argument] if a single-choice question has more or fewer
    than one label. *)
let selections_to_answers sel =
  let multi_ans q = List.assq q sel in
  let single_ans q =
    match multi_ans q with
    | [ label ] -> label
    | _ -> invalid_arg "Needs exactly one choice, given multiple"
  in
  to_answers ~flavor:(single_ans flavor_q) ~allergens:(multi_ans allergens_q)
    ~restrict:(multi_ans restrict_q) ~time:(single_ans time_q)
    ~serving:(single_ans serving_q) ~occasion:(multi_ans occasion_q)
