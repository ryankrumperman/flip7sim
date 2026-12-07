#' Estimate expected score with action cards
#'
#' Repeatedly simulate the remainder of a round with
#' \code{\link{simulate_round}} and estimate the focal player's mean terminal
#' score. The focal player is first in turn order. All players are assumed
#' active. The estimate is conditional on the supplied hands, known removed
#' cards, and strategies.
#'
#' The added action-card policies are documented in
#' \code{\link{simulate_round}}. In brief, Second Chance is automatic,
#' Freeze targets the highest-scoring active opponent, and Flip Three gives its
#' target up to three forced draws before checking their strategy again.
#'
#' @param player_hand The focal player's current hand, including optional
#'   \code{"second_chance"}.
#' @param other_hands List of current hands for the other players. Defaults to
#'   no other players.
#' @param player_strategy One supported strategy for the focal player:
#'   \code{"all_or_nothing"}, \code{"stop_at_30"}, or
#'   \code{"stop_on_high_card"}.
#' @param other_strategies Character vector with one strategy per other hand.
#' @param B Number of Monte Carlo replications; must be a finite whole number
#'   of at least 2.
#' @param known_cards Optional vector of any number cards, modifiers, or action
#'   cards already removed from the deck.
#' @return A one-row data frame with \code{expected_score}, its Monte Carlo
#'   standard error (\code{mcse}), and the number of replications
#'   (\code{simulations}). The MCSE is the sample standard deviation of
#'   simulated scores divided by \eqn{\sqrt{B}}.
#' @examples
#' set.seed(624)
#' estimate_expected_score(
#'   player_hand = 0:5,
#'   player_strategy = "all_or_nothing",
#'   B = 100
#' )
#' @export
estimate_expected_score <- function(
    player_hand,
    other_hands = list(),
    player_strategy,
    other_strategies = character(0),
    B = 10000L,
    known_cards = character(0)) {
  if (!is.numeric(B) || length(B) != 1L || is.na(B) ||
      !is.finite(B) || B < 2 || B != floor(B)) {
    stop("B must be one finite whole number of at least 2.")
  }

  valid_strategies <- c(
    "all_or_nothing", "stop_at_30", "stop_on_high_card"
  )
  if (!is.character(player_strategy) || length(player_strategy) != 1L ||
      is.na(player_strategy) || !player_strategy %in% valid_strategies) {
    stop("player_strategy must be one of: ", paste(valid_strategies, collapse = ", "), ".")
  }
  if (is.null(other_hands)) other_hands <- list()
  if (!is.list(other_hands)) {
    stop("other_hands must be a list with one entry per other player.")
  }
  if (!is.character(other_strategies) ||
      length(other_strategies) != length(other_hands) ||
      anyNA(other_strategies) ||
      any(!other_strategies %in% valid_strategies)) {
    stop("other_strategies must provide one valid strategy per other hand.")
  }

  all_hands <- c(list(player_hand), other_hands)
  all_strategies <- c(player_strategy, other_strategies)
  player_points <- rep(0, length(all_hands))
  final_scores <- numeric(B)
  for (replication in seq_len(B)) {
    result <- simulate_round(
      player_points = player_points,
      strategies = all_strategies,
      player_hands = all_hands,
      known_cards = known_cards
    )
    final_scores[replication] <- result$points_total[1L]
  }

  data.frame(
    expected_score = mean(final_scores),
    mcse = stats::sd(final_scores) / sqrt(B),
    simulations = B,
    row.names = NULL
  )
}
