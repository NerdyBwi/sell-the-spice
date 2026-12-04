open SpiceLib
module C = Combat
module E = Enemies
module P = Player
module G = Goods

let d = false
(* debug switch*)

(** debug point *)
let dbp s = if d then print_endline (Printf.sprintf "Debugging: %s" s)

let seed = 1
let rng = Random.State.make [| seed |]
(* ===========================================================================
   demo helper functions
   =========================================================================== *)

let print_error = function
  | Ok () -> ()
  | Error e -> print_endline e

let demo_card = Cards.(generate_card Common rng)

let build_jim () =
  let jim = P.init_player "jim" 100 2 25 15 5 in
  print_error (P.add_card demo_card jim);
  print_error (P.add_card demo_card jim);
  jim

let build_fat_jim () =
  let jim = P.init_player "jim" 100 2 25 15 5 in
  for i = 0 to 14 do
    print_error (P.add_card demo_card jim)
  done;
  jim

let build_tom () = E.make_enemy "tom" 10 9 8 7

(** [string_of_keyword keyword] returns a readable name for a card keyword. *)
let string_of_keyword = function
  | Cards.Attack -> "Attack"
  | Cards.Defend -> "Defend"
  | Cards.Heal -> "Heal"
  | Cards.Draw -> "Draw"
  | Cards.Buff -> "Buff"

let construct_hand_string cards =
  (*==========================EXAMPLE===========================================
|1) Attack val* |2) Debuff val  |3) Defend val  |4) Heal val    |5) Draw val    |
|--- Cost val --|--- Cost val --|--- Cost val --|--- Cost val --|--- Cost val --|
|Name Here      |Name Here      |Name Here      |Name Here      |Name Here      |
|Name Line 2    |Name Line 2    |Name Line 2    |Name Line 2    |Name Line 2    |
  ============================================================================
  asterisk is for multi effect cards *)
  let three_digit_str i =
    (* creates a 3 character long string out of any int, with spaces padded in
       the back *)
    if i > 99 then string_of_int (min i 999)
    else if i > 9 then string_of_int i ^ " "
    else if i >= 0 then string_of_int i ^ "  "
    else if i > -10 then string_of_int i ^ " "
    else string_of_int (max i (-99))
  in

  let length_string i s =
    (* forces a string to be of length i *)
    if String.length s <= i then
      let padding = String.make (i - String.length s) ' ' in
      s ^ padding
    else String.sub s 0 i
  in

  let rec construct_loop e_acc c_acc n_acc1 n_acc2 counter lst =
    match lst with
    | [] -> Printf.sprintf "%s\n%s\n%s\n%s" e_acc c_acc n_acc1 n_acc2
    | card :: rest ->
        let effects = Cards.get_card_effect card in
        let e_acc' =
          e_acc
          ^
          match effects with
          | (eff, value) :: [] ->
              (* one effect *)
              string_of_int counter ^ ") " ^ string_of_keyword eff ^ " "
              ^ three_digit_str value ^ "  |"
          | (eff1, value1) :: rest ->
              (* multiple effects *)
              string_of_int counter ^ ") " ^ string_of_keyword eff1 ^ " "
              ^ three_digit_str value1 ^ "* |"
          | [] -> failwith "Card has no effect"
        in
        let c_acc' =
          c_acc
          ^ Printf.sprintf "--- Cost %s --|"
              (card |> Cards.get_card_energy |> three_digit_str)
        in
        let card_name_str = String.trim (Cards.get_card_name card) in
        let name_len = String.length card_name_str in
        if name_len > 15 then
          let name_line1 = String.sub card_name_str 0 15 in
          let name_line2 =
            String.sub card_name_str 16 (min (name_len - 15) 15)
            |> length_string 15
          in
          let n_acc1' = n_acc1 ^ name_line1 ^ "|" in
          let n_acc2' = n_acc2 ^ name_line2 ^ "|" in
          construct_loop e_acc' c_acc' n_acc1' n_acc2' (counter + 1) rest
        else (* name can fit on the first line *)
          let name_line1 =
            String.sub card_name_str 0 name_len |> length_string 15
          in
          let n_acc1' = n_acc1 ^ name_line1 ^ "|" in
          let n_acc2' = n_acc2 ^ "               |" in
          construct_loop e_acc' c_acc' n_acc1' n_acc2' (counter + 1) rest
  in
  construct_loop "|" "|" "|" "|" 1 cards

let combat_print_demo c =
  let p = C.get_player c in
  let p_name, p_atk, p_hp, p_mhp, p_gd, p_b =
    P.(get_name p, get_atk p, get_hp p, get_max_hp p, get_gold p, C.get_block c)
  in
  let es = C.get_enemies c in
  let e =
    match es with
    | [] -> failwith "how are there no enemies in here bruh"
    | h :: t -> h
  in
  let e_name, e_atk, e_hp, e_mhp, e_gd, e_b =
    E.
      ( get_name e,
        get_atk e,
        get_hp e,
        get_max_hp e,
        get_gold_drop rng e,
        get_block e )
  in
  let h, i_played, turn = (C.get_hand c, C.get_energy c, C.get_turn c) in
  let selected_card_str =
    match C.get_selected_card_opt c with
    | None -> "None"
    | Some card -> Cards.get_card_name card
  in
  let lester =
    Printf.sprintf
      "Player: %s\n\
      \ ATK: %d | HP: %d/%d | BLOCK: %d | GLD: %d\n\n\
       Enemy: %s\n\
       ATK:%d | HP: %d/%d | BLOCK: %d | GLD: %d\n\
       Intent: %s\n\n\
       Turn:%d | Energy: %d\n\n\
      \ Your current cards:\n\
       %s\n\n\n\
      \ Currently selected card: %s"
      p_name p_atk p_hp p_mhp p_b p_gd e_name e_atk e_hp e_mhp e_b e_gd
      (E.intent_to_string e) turn i_played (construct_hand_string h)
      selected_card_str
  in
  print_endline lester

(* ===========================================================================
   demo function
   =========================================================================== *)

let init_combat_demo player_builder enemy_builder =
  let player = player_builder () in
  let tom = enemy_builder () in
  let enemies = [ tom ] in
  let combat_state = C.init_combat rng player enemies in
  combat_print_demo combat_state;
  while not (C.is_over combat_state) do
    print_endline
      "waiting on an input (input a number to select a card.\n\
       when a card is selected, press 1 to use it, 2 to cancel, or 3 to \
       inspect): ";
    let input = read_line () |> int_of_string_opt in
    C.run_combat rng combat_state input;
    print_endline "\027[2J\027[H";
    flush stdout;
    combat_print_demo combat_state
    (* print_endline ("debugging: determined tom = alive is " ^ string_of_bool
       (E.check_alive tom));

       print_endline ("debugging: status of combat = is_over is " ^
       string_of_bool (C.is_over combat_state)) *)
  done;
  print_endline "Combat Over"

(* ===========================================================================
   running the thing
   =========================================================================== *)

(* let () = init_combat_demo build_jim build_tom *)
let () = init_combat_demo build_fat_jim build_tom
