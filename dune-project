(lang dune 3.24)

(name Sell_The_Spice)

(generate_opam_files true)

(source
 (github NerdyBwi/sell-the-spice))

(authors
 "Brian Chen"
 "Anish Dhawan"
 "Owen Dong"
 "Gabriel Xu"
 "Nuo Xiang Yan")

(maintainers
 "Brian Chen"
 "Anish Dhawan"
 "Owen Dong"
 "Gabriel Xu"
 "Nuo Xiang Yan")

(package
 (name Sell_The_Spice)
 (synopsis "A terminal roguelike deckbuilder about trading spices")
 (description
  "Sell the Spice is a turn-based roguelike deckbuilder played in the terminal. You are a merchant travelling between shops and fights: buy cards and goods, survive combat, and finish with as much gold and goods score as you can.")
 (depends
  ocaml
  (ounit2 :with-test)))

; See the complete stanza docs at https://dune.readthedocs.io/en/stable/reference/dune-project/index.html
