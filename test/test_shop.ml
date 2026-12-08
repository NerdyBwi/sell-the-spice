open OUnit2
open SpiceLib

let tests =
  [
    ( "sell price is 80% of the price, capped at the score" >:: fun _ ->
      List.iter
        (fun g ->
          assert_equal ~msg:(Goods.name g) ~printer:string_of_int
            (min (Goods.price g * 8 / 10) (Goods.score g))
            (Shop.sell_price g))
        Goods.all );
    ( "buying a good takes its price and adds it to the inventory" >:: fun _ ->
      let player = Player.init_player "Tester" 100 5 1000 10 10 in
      let shop = Shop.init_shop (Random.State.make [| 7 |]) player in
      let name, _, _, price, _ = List.nth (Shop.get_menu_data shop) 3 in
      let good = Option.get (Goods.of_name name) in
      ignore (Shop.run_shop shop (Some 4));
      let _, result = Shop.run_shop shop (Some 1) in
      assert_equal Shop.Complete result;
      assert_equal ~printer:string_of_int (1000 - price)
        (Player.get_gold player);
      assert_equal [| (good, 1) |] (Player.get_goods player) );
    ( "buying without enough gold changes nothing" >:: fun _ ->
      let player = Player.init_player "Tester" 100 5 0 10 10 in
      let shop = Shop.init_shop (Random.State.make [| 7 |]) player in
      ignore (Shop.run_shop shop (Some 4));
      let _, result = Shop.run_shop shop (Some 1) in
      assert_equal Shop.Not_enough_gold result;
      assert_equal ~printer:string_of_int 0 (Player.get_gold player);
      assert_equal [||] (Player.get_goods player) );
    ( "selling a good pays its sell price" >:: fun _ ->
      let salt = Option.get (Goods.of_name "Salt") in
      let player = Player.init_player "Tester" 100 5 100 10 10 in
      ignore (Player.add_good salt 3 player);
      let shop = Shop.init_shop (Random.State.make [| 7 |]) player in
      ignore (Shop.run_shop shop (Some 7));
      ignore (Shop.run_shop shop (Some 1));
      let _, result = Shop.run_shop shop (Some 1) in
      assert_equal Shop.Complete result;
      assert_equal ~printer:string_of_int
        (100 + Shop.sell_price salt)
        (Player.get_gold player);
      assert_equal [| (salt, 2) |] (Player.get_goods player) );
  ]

let () = run_test_tt_main ("Shop" >::: tests)
