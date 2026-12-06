open OUnit2
open SpiceLib

let capture_output f =
  let path = Filename.temp_file "display_test" ".txt" in
  let channel = open_out_bin path in
  flush stdout;
  let stdout_fd = Unix.descr_of_out_channel stdout in
  let saved_stdout = Unix.dup stdout_fd in
  Unix.dup2 (Unix.descr_of_out_channel channel) stdout_fd;
  let restore () =
    flush stdout;
    Unix.dup2 saved_stdout stdout_fd;
    Unix.close saved_stdout;
    close_out channel
  in
  (try f ()
   with exn ->
     restore ();
     Sys.remove path;
     raise exn);
  restore ();
  let input = open_in_bin path in
  let length = in_channel_length input in
  let output = really_input_string input length in
  close_in input;
  Sys.remove path;
  output

let contains text fragment =
  let text_len = String.length text and fragment_len = String.length fragment in
  let rec search index =
    if index + fragment_len > text_len then false
    else if String.sub text index fragment_len = fragment then true
    else search (index + 1)
  in
  search 0

let make_player () = Player.init_player "Test Merchant" 100 5 45 10 10
let make_rng () = Random.State.make [| 42 |]

let test_print_sell_menu_includes_gold_page_and_options _ =
  let player = make_player () in
  let output =
    capture_output (fun () ->
        Display.print_sell_menu
          [ ("Vanilla x1", 30); ("Cinnamon x1", 10) ]
          1 2 player)
  in
  assert_bool "prints SELL GOODS heading"
    (String.starts_with ~prefix:"\n========== SELL GOODS ==========\n" output);
  assert_bool "prints current gold" (contains output "Gold: 45");
  assert_bool "prints goods" (contains output "Vanilla x1 - 30 gold each");
  assert_bool "prints page counter" (contains output "Page 1/2");
  assert_bool "prints selling options" (contains output "8. Next page")

let test_print_sell_menu_empty_page _ =
  let output =
    capture_output (fun () -> Display.print_sell_menu [] 1 1 (make_player ()))
  in
  assert_bool "shows empty-page message"
    (contains output "You have no goods on this page.")

let test_print_hand_empty _ =
  let output = capture_output (fun () -> Display.print_hand []) in
  assert_bool "shows empty hand" (contains output "No cards in hand.")

let test_print_combat_status_leaves_blank_line_after_hand _ =
  let output =
    capture_output (fun () ->
        Display.print_combat_status (make_player ()) [] [] 0 0 1)
  in
  assert_bool "ends with a blank line after the hand"
    (Filename.check_suffix output "No cards in hand.\n\n")

let test_print_stage _ =
  let output = capture_output (fun () -> Display.print_stage 9 10) in
  assert_bool "prints stage number" (contains output "STAGE 9 / 10")

let suite =
  "display tests"
  >::: [
         "sell menu includes gold and page"
         >:: test_print_sell_menu_includes_gold_page_and_options;
         "sell menu empty page" >:: test_print_sell_menu_empty_page;
         "empty hand" >:: test_print_hand_empty;
         "combat status blank line"
         >:: test_print_combat_status_leaves_blank_line_after_hand;
         "stage heading" >:: test_print_stage;
       ]

let () = run_test_tt_main suite
