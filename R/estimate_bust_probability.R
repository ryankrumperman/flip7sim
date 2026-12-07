#' Estimate next-draw bust probability with Second Chance
#'
#' Repeatedly draw one card from the remaining 94-card deck. A duplicate number
#' is a bust only when the focal player does not hold a Second Chance. The
#' estimate is conditional on the supplied hands and \code{known_cards}.
#'
#' @param player_hand The focal player's current hand, including optional
#'   \code{"second_chance"}.
#' @param other_hands List of current hands for the other players. Defaults to
#'   no other players.
#' @param B Number of Monte Carlo replications; must be a finite positive whole
#'   number.
#' @param known_cards Optional vector of any number cards, modifiers, or action
#'   cards already removed from the deck. Repeated labels are allowed up to
#'   their deck multiplicity.
#' @return A one-row data frame with \code{bust_probability}, its binomial
#'   Monte Carlo standard error (\code{mcse}), the number of replications
#'   (\code{simulations}), and the number of simulated busts (\code{busts}).
#' @examples
#' set.seed(624)
#' estimate_bust_probability(player_hand = 0:5, B = 100)
#' @export
estimate_bust_probability <- function(
    player_hand,
    other_hands = list(),
    B = 10000L,
    known_cards = character(0)) {
  if (!is.numeric(B) || length(B) != 1L || is.na(B) ||
      !is.finite(B) || B < 1 || B != floor(B)) {
    stop("B must be one finite, positive whole number.")
  }

  validate_hand <- function(hand, hand_name) {
    if (is.null(hand) || length(hand) == 0L) return(character(0))
    if (!is.atomic(hand) || !(is.numeric(hand) || is.character(hand))) {
      stop(hand_name, " must be a numeric or character vector of card labels.")
    }
    if (is.numeric(hand) &&
        (anyNA(hand) || any(!is.finite(hand)) || any(hand != floor(hand)))) {
      stop(hand_name, " number cards must be finite whole numbers.")
    }
    hand <- as.character(hand)
    allowed <- c(
      as.character(0:12), "x2", "+2", "+4", "+6", "+8", "+10",
      "second_chance"
    )
    if (anyNA(hand) || any(!hand %in% allowed)) {
      stop(hand_name, " contains an unsupported card label.")
    }
    if (anyDuplicated(hand[hand %in% as.character(0:12)])) {
      stop(hand_name, " cannot contain duplicate number cards.")
    }

    hand
  }

  player_hand <- validate_hand(player_hand, "player_hand")
  if (is.null(other_hands)) other_hands <- list()
  if (!is.list(other_hands)) {
    stop("other_hands must be a list with one entry per other player.")
  }
  other_hands <- lapply(seq_along(other_hands), function(player) {
    validate_hand(other_hands[[player]], paste0("other_hands[[", player, "]]") )
  })
  if (is.null(known_cards)) known_cards <- character(0)
  if (!is.atomic(known_cards) ||
      !(is.numeric(known_cards) || is.character(known_cards))) {
    stop("known_cards must be a numeric or character vector of card labels.")
  }
  if (is.numeric(known_cards) &&
      (anyNA(known_cards) || any(!is.finite(known_cards)) ||
        any(known_cards != floor(known_cards)))) {
    stop("Numeric known_cards must be finite whole numbers.")
  }
  known_cards <- as.character(known_cards)
  allowed_known_cards <- c(
    as.character(0:12), "x2", "+2", "+4", "+6", "+8", "+10",
    "second_chance", "freeze", "flip_three"
  )
  if (anyNA(known_cards) || any(!known_cards %in% allowed_known_cards)) {
    stop("known_cards contains an unsupported card label.")
  }

  deck <- c(
    rep(as.character(0:12), times = c(1, 1:12)),
    "x2", "+2", "+4", "+6", "+8", "+10",
    rep("second_chance", 3L), rep("freeze", 3L), rep("flip_three", 3L)
  )
  for (hand in c(list(player_hand), other_hands)) {
    for (card in hand) {
      position <- match(card, deck)
      if (is.na(position)) {
        stop("The supplied hands contain more copies of a card than the deck.")
      }
      deck <- deck[-position]
    }
  }
  for (card in known_cards) {
    position <- match(card, deck)
    if (is.na(position)) {
      stop("The supplied hands and known_cards contain more copies of a card than the deck.")
    }
    deck <- deck[-position]
  }
  if (!length(deck)) stop("No cards remain in the deck to simulate a next draw.")

  player_numbers <- player_hand[player_hand %in% as.character(0:12)]
  has_second_chance <- sum(player_hand == "second_chance")
  busts <- logical(B)
  for (replication in seq_len(B)) {
    drawn_card <- deck[sample.int(length(deck), 1L)]
    busts[replication] <- has_second_chance == 0L && drawn_card %in% player_numbers
  }

  bust_probability <- mean(busts)
  data.frame(
    bust_probability = bust_probability,
    mcse = sqrt(bust_probability * (1 - bust_probability) / B),
    simulations = B,
    busts = sum(busts),
    row.names = NULL
  )
}
