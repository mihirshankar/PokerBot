open GameState
open Card
open Yojson.Basic.Util
module StringMap = Map.Make (String)

type range_table = {
  ip : float StringMap.t;
  oop : float StringMap.t;
}

let map_of_json (j : Yojson.Basic.t) : float StringMap.t =
  j |> to_assoc
  |> List.fold_left
       (fun m (k, v) -> StringMap.add k (to_float v) m)
       StringMap.empty

let load_ranges (ip_path : string) (oop_path : string) : range_table =
  let ip_json = Yojson.Basic.from_file ip_path in
  let oop_json = Yojson.Basic.from_file oop_path in
  { ip = map_of_json ip_json; oop = map_of_json oop_json }

let ranges_ref : range_table option ref = ref None

let init_ranges (ip_path : string) (oop_path : string) : unit =
  ranges_ref := Some (load_ranges ip_path oop_path)

let get_ranges () : range_table =
  match !ranges_ref with
  | Some r -> r
  | None -> failwith "solver: call init_ranges BEFORE playing a hand"

let rank_char = function
  | Ace -> 'A'
  | King -> 'K'
  | Queen -> 'Q'
  | Jack -> 'J'
  | Ten -> 'T'
  | Nine -> '9'
  | Eight -> '8'
  | Seven -> '7'
  | Six -> '6'
  | Five -> '5'
  | Four -> '4'
  | Three -> '3'
  | Two -> '2'

let key_of_cards = function
  | [ c1; c2 ] ->
      let r1_c = rank_char (get_rank c1) and r2_c = rank_char (get_rank c2) in
      if get_rank c1 = get_rank c2 then
        String.make 1 r1_c ^ String.make 1 r2_c (* “AA”, “99”, … *)
      else
        let hi, lo =
          if rank_value c1 >= rank_value c2 then (r1_c, r2_c) else (r2_c, r1_c)
        in
        let suited_flag = if get_suit c1 = get_suit c2 then 's' else 'o' in
        Printf.sprintf "%c%c%c" hi lo suited_flag
  | _ -> invalid_arg "key_of_cards: needs exactly two cards"

let bot_in_position (st : GameState.state) : bool = st.player_first

let output_decision (st : GameState.state) (cards : card list) : bool =
  let ranges = get_ranges () in
  let table = if bot_in_position st then ranges.ip else ranges.oop in
  let key = key_of_cards cards in
  let freq =
    match StringMap.find_opt key table with
    | Some f -> f
    | None -> 0.0
  in
  Random.self_init ();
  Random.float 1.0 < freq (* true → shove | false → fold *)
