set.seed(624)

bust_with_second_chance <- flip7sim::estimate_bust_probability(
  player_hand = c(0:5, "second_chance"),
  B = 1000
)
expect_equal(bust_with_second_chance$bust_probability, 0)
expect_equal(bust_with_second_chance$mcse, 0)

bust_with_multiple_second_chances <- flip7sim::estimate_bust_probability(
  player_hand = c(0:5, "second_chance", "second_chance"),
  B = 100
)
expect_equal(bust_with_multiple_second_chances$bust_probability, 0)

bust_without_second_chance <- flip7sim::estimate_bust_probability(
  player_hand = 0:5,
  B = 10000
)
exact_bust_probability <- 10 / (94 - 6)
expect_true(
  abs(bust_without_second_chance$bust_probability - exact_bust_probability) <=
    4 * bust_without_second_chance$mcse
)

set.seed(624)
rounds <- lapply(seq_len(500), function(i) {
  flip7sim::simulate_round(
    player_points = c(0, 0, 0),
    strategies = rep("all_or_nothing", 3)
  )
})

second_chance_use <- vapply(rounds, function(x) any(x$second_chance_used > 0), logical(1))
freeze_occurred <- vapply(rounds, function(x) any(!is.na(x$frozen_on)), logical(1))
flip_three_occurred <- vapply(rounds, function(x) any(x$flip_three_draws > 0), logical(1))
expect_true(any(second_chance_use))
expect_true(any(freeze_occurred))
expect_true(any(flip_three_occurred))

expect_true(all(vapply(rounds, function(x) {
  all(x$second_chance_used <= x$number_cards_drawn)
}, logical(1))))
expect_true(all(vapply(rounds, function(x) {
  all(x$cards_drawn == x$number_cards_drawn + x$special_cards_drawn)
}, logical(1))))
expect_true(all(vapply(rounds, function(x) {
  all(is.na(x$busted_on[!is.na(x$frozen_on)]))
}, logical(1))))
expect_true(all(vapply(rounds, function(x) {
  all(x$flip_three_draws <= x$cards_drawn)
}, logical(1))))

modifier_hand <- list(c(1:6, "x2", "+10"))
modifier_result <- flip7sim::simulate_round(
  player_points = 0,
  strategies = "stop_at_30",
  player_hands = modifier_hand
)
expect_equal(modifier_result$points_total, 52)
expect_equal(modifier_result$stayed_on, 0L)

set.seed(624)
expected_score <- flip7sim::estimate_expected_score(
  player_hand = 0:5,
  player_strategy = "all_or_nothing",
  B = 100
)
expect_equal(expected_score$simulations, 100L)
expect_true(is.finite(expected_score$expected_score))
expect_true(is.finite(expected_score$mcse))

set.seed(624)
flip7_probability <- flip7sim::estimate_flip7_probability(
  player_hand = 0:5,
  B = 100
)
expect_equal(flip7_probability$simulations, 100L)
expect_true(flip7_probability$flip7_probability >= 0)
expect_true(flip7_probability$flip7_probability <= 1)

action_deck <- c(
  rep(as.character(0:12), times = c(1, 1:12)),
  "x2", "+2", "+4", "+6", "+8", "+10",
  rep("second_chance", 3L),
  rep("freeze", 3L),
  rep("flip_three", 3L)
)
remaining_after_hand <- action_deck
for (card in as.character(0:5)) {
  remaining_after_hand <- remaining_after_hand[-match(card, remaining_after_hand)]
}
action_known_cards <- remaining_after_hand[remaining_after_hand != "2"]

known_card_bust <- flip7sim::estimate_bust_probability(
  player_hand = 0:5,
  known_cards = action_known_cards,
  B = 100
)
expect_equal(known_card_bust$bust_probability, 1)

known_card_score <- flip7sim::estimate_expected_score(
  player_hand = 0:5,
  player_strategy = "all_or_nothing",
  known_cards = action_known_cards,
  B = 10
)
expect_equal(known_card_score$expected_score, 0)

known_card_flip7 <- flip7sim::estimate_flip7_probability(
  player_hand = 0:5,
  known_cards = action_known_cards,
  B = 10
)
expect_equal(known_card_flip7$flip7_probability, 0)

known_card_bust_protected <- flip7sim::estimate_bust_probability(
  player_hand = c(0:5, "second_chance"),
  known_cards = action_known_cards[-match("second_chance", action_known_cards)],
  B = 100
)
expect_equal(known_card_bust_protected$bust_probability, 0)

known_card_round <- flip7sim::simulate_round(
  player_points = 0,
  strategies = "all_or_nothing",
  player_hands = list(0:5),
  known_cards = action_known_cards
)
expect_equal(known_card_round$busted_on, 1L)

expect_error(
  flip7sim::simulate_round(
    player_points = 0,
    strategies = "all_or_nothing",
    player_hands = list(0:5),
    known_cards = action_deck
  )
)
