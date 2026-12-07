set.seed(624)

exact_bust_probability <- 10 / 88
bust_result <- flip7sim::estimate_bust_probability(
  player_hand = 0:5,
  B = 10000
)
expect_equal(bust_result$simulations, 10000L)
expect_true(
  abs(bust_result$bust_probability - exact_bust_probability) <=
    4 * bust_result$mcse
)
expect_equal(
  bust_result$mcse,
  sqrt(
    bust_result$bust_probability *
      (1 - bust_result$bust_probability) / bust_result$simulations
  )
)

protected_result <- flip7sim::estimate_bust_probability(
  player_hand = c(0:5, "second_chance"),
  B = 1000
)
expect_equal(protected_result$bust_probability, 0)
expect_equal(protected_result$mcse, 0)

set.seed(624)
round_result <- flip7sim::simulate_round(
  player_points = c(0, 0),
  strategies = c("stop_at_30", "all_or_nothing")
)
expect_equal(nrow(round_result), 2L)
expect_true(all(round_result$cards_drawn >= 0))

set.seed(624)
score_result <- flip7sim::estimate_expected_score(
  player_hand = 0:5,
  player_strategy = "all_or_nothing",
  B = 100
)
expect_equal(score_result$simulations, 100L)
expect_true(is.finite(score_result$expected_score))
expect_true(score_result$mcse >= 0)

set.seed(624)
flip7_result <- flip7sim::estimate_flip7_probability(
  player_hand = 0:5,
  B = 100
)
expect_equal(flip7_result$simulations, 100L)
expect_true(flip7_result$flip7_probability >= 0)
expect_true(flip7_result$flip7_probability <= 1)

action_deck <- c(
  rep(as.character(0:12), times = c(1, 1:12)),
  "x2", "+2", "+4", "+6", "+8", "+10",
  rep("second_chance", 3L), rep("freeze", 3L), rep("flip_three", 3L)
)
remaining_after_hand <- action_deck
for (card in as.character(0:5)) {
  remaining_after_hand <- remaining_after_hand[-match(card, remaining_after_hand)]
}
known_card_round_cards <- remaining_after_hand[remaining_after_hand != "2"]
known_card_round <- flip7sim::simulate_round(
  player_points = 0,
  strategies = "all_or_nothing",
  player_hands = list(0:5),
  known_cards = known_card_round_cards
)
expect_equal(nrow(known_card_round), 1L)
expect_equal(known_card_round$busted_on, 1L)

expect_error(
  flip7sim::simulate_round(
    player_points = 0,
    strategies = "all_or_nothing",
    player_hands = list(0:5),
    known_cards = c(rep("12", 13))
  )
)
