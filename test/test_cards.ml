open OUnit2
open SpiceLib
open SpiceLib.Cards

let make_seed seed = Random.State.make [| seed |]

let test_generate_pool =
  let seed = make_seed 25 in
  let card = Cards.generate_card Cards.Common seed in
  assert_bool "Should generate a common card" (card = common1 || card = common2)

let test_generate_common =
  let seed = make_seed 25 in
  let card = Cards.generate_card Cards.Common seed in
  assert_bool "Should generate a common card" (card = common1 || card = common2)

let test_generate_uncommon =
  let seed = make_seed 25 in
  let card = Cards.generate_card Cards.Uncommon seed in
  assert_bool "Should generate an uncommon card"
    (card = uncommon1 || card = uncommon2)

let test_generate_rare =
  let seed = make_seed 25 in
  let card = Cards.generate_card Cards.Rare seed in
  assert_bool "Should generate a rare card" (card = rare1 || card = rare2)

let test_deterministic_generation =
  let seed1 = make_seed 123 in
  let seed2 = make_seed 123 in
  let card1 = Cards.generate_card Cards.Common seed1 in
  let card2 = Cards.generate_card Cards.Common seed2 in
  assert_equal card1 card2
