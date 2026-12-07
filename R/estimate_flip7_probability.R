#' Estimate Flip 7 probability with action cards
#'
#' Repeatedly simulate the remainder of the round with
#' \code{\link{simulate_round}} and estimate the probability that
#' the focal player completes Flip 7. The focal player uses
#' \code{"all_or_nothing"} and is
#' first in turn order; other players use their supplied strategies. Known
#' removed cards can be supplied through \code{known_cards}.
#'
#' @param player_hand The focal player's current hand, including optional
#'   \code{"second_chance"}.
#' @param other_hands List of current hands for the other players. Defaults to
#'   no other players.
#' @param other_strategies Character vector with one strategy per other hand.
#' @param B Number of Monte Carlo replications; must be a finite positive whole
#'   number.
#' @param known_cards Optional vector of any number cards, modifiers, or action
#'   cards already removed from the deck.
#' @return A one-row data frame with \code{flip7_probability}, its binomial
#'   Monte Carlo standard error (\code{mcse}), the number of replications
#'   (\code{simulations}), and the number of Flip 7 completions
#'   (\code{flip7_completions}).
#' @examples
#' set.seed(624)
#' estimate_flip7_probability(player_hand = 0:5, B = 100)
#' @export
estimate_flip7_probability <- function(
    player_hand,
    other_hands = list(),
    other_strategies = character(0),
    B = 10000L,
    known_cards = character(0)) {
  if (!is.numeric(B) || length(B) != 1L || is.na(B) ||
      !is.finite(B) || B < 1 || B != floor(B)) {
    stop("B must be one finite, positive whole number.")
  }
  if (is.null(other_hands)) other_hands <- list()
  if (!is.list(other_hands)) {
    stop("other_hands must be a list with one entry per other player.")
  }
  valid_strategies <- c(
    "all_or_nothing", "stop_at_30", "stop_on_high_card"
  )
  if (!is.character(other_strategies) ||
      length(other_strategies) != length(other_hands) ||
      anyNA(other_strategies) ||
      any(!other_strategies %in% valid_strategies)) {
    stop("other_strategies must provide one valid strategy per other hand.")
  }

  all_hands <- c(list(player_hand), other_hands)
  all_strategies <- c("all_or_nothing", other_strategies)
  player_points <- rep(0, length(all_hands))
  completed_flip7 <- logical(B)
  for (replication in seq_len(B)) {
    result <- simulate_round(
      player_points = player_points,
      strategies = all_strategies,
      player_hands = all_hands,
      known_cards = known_cards
    )
    completed_flip7[replication] <- result$completed_flip7[1L]
  }

  flip7_probability <- mean(completed_flip7)
  data.frame(
    flip7_probability = flip7_probability,
    mcse = sqrt(flip7_probability * (1 - flip7_probability) / B),
    simulations = B,
    flip7_completions = sum(completed_flip7),
    row.names = NULL
  )
}
