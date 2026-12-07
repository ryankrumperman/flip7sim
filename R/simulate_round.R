#' Simulate a Flip 7 round with action cards
#'
#' This parallel implementation extends \code{\link{simulate_round}} with Second Chance,
#' Freeze, and Flip Three. Cards are drawn without replacement. A duplicate
#' number uses a held Second Chance automatically, if available. Freeze targets
#' the highest-scoring active opponent; ties are broken by turn order after the
#' player who drew it. Flip Three targets the next active opponent in turn order
#' (or the sole active player) and gives them up to three forced draws. The
#' target's strategy is checked again after the batch.
#'
#' A player may hold multiple Second Chance cards. Each duplicate bust consumes
#' one held copy; another copy of Second Chance drawn during the round simply
#' adds to the player's count.
#' Action cards drawn during a Flip Three batch are resolved after that batch.
#' These targeting policies are explicit assumptions, not optimal-play claims.
#'
#' The 94-card deck contains 79 number cards, three each of Second Chance,
#' Freeze, and Flip Three, and six score modifiers. Revealed cards outside the
#' supplied hands can be given through \code{known_cards}.
#'
#' @param player_points Numeric vector of finite, non-negative starting point
#'   totals, one per player. Names are used as player labels.
#' @param strategies Character vector with one strategy per player, in the same
#'   order as \code{player_points}: \code{"all_or_nothing"},
#'   \code{"stop_at_30"}, or \code{"stop_on_high_card"}.
#' @param player_hands Optional list of hands, one per player. A hand may contain
#'   number cards as numbers or character labels, supported score modifiers,
#'   and any number of \code{"second_chance"} cards. Freeze and Flip Three are resolved when
#'   drawn and cannot be held as starting cards.
#' @param known_cards Optional numeric or character vector of revealed cards
#'   discarded or otherwise removed from the deck. These are additional to
#'   \code{player_hands}; repeated labels represent separate copies and are
#'   checked against deck multiplicities.
#'
#' @return A data frame with one row per player, including the columns returned
#'   plus \code{has_second_chance}, \code{second_chance_used}, and
#'   \code{frozen_on}. The \code{flip_three_draws} column counts draws taken
#'   during Flip Three batches.
#'
#' @examples
#' set.seed(624)
#' simulate_round(
#'   player_points = c(0, 0),
#'   strategies = c("stop_at_30", "all_or_nothing")
#' )
#' @export
simulate_round <- function(
    player_points,
    strategies,
    player_hands = NULL,
    known_cards = character(0)) {
  if (!is.numeric(player_points) || length(player_points) == 0L ||
      anyNA(player_points) || any(!is.finite(player_points)) ||
      any(player_points < 0)) {
    stop("player_points must be a non-empty numeric vector of finite, non-negative totals.")
  }

  player_names <- names(player_points)
  if (is.null(player_names)) {
    player_names <- paste("Player", seq_along(player_points))
  } else if (anyNA(player_names) || any(!nzchar(player_names))) {
    stop("Names in player_points must be non-missing and non-empty.")
  }

  valid_strategies <- c(
    "all_or_nothing", "stop_at_30", "stop_on_high_card"
  )
  if (!is.character(strategies) || length(strategies) != length(player_points) ||
      anyNA(strategies) || any(!strategies %in% valid_strategies)) {
    stop(
      "strategies must provide one valid strategy per player: ",
      paste(valid_strategies, collapse = ", "), "."
    )
  }

  n_players <- length(player_points)
  if (is.null(player_hands) ||
      (is.list(player_hands) && length(player_hands) == 0L)) {
    player_hands <- rep(list(character(0)), n_players)
  } else if (!is.list(player_hands) || length(player_hands) != n_players) {
    stop("player_hands must be NULL or a list with one entry per player.")
  }

  number_labels <- as.character(0:12)
  modifier_labels <- c("x2", "+2", "+4", "+6", "+8", "+10")
  valid_hand_labels <- c(number_labels, modifier_labels, "second_chance")
  player_hands <- lapply(seq_len(n_players), function(player) {
    hand <- player_hands[[player]]
    if (is.null(hand) || length(hand) == 0L) return(character(0))
    if (!is.atomic(hand) || !(is.numeric(hand) || is.character(hand))) {
      stop("Each player hand must be a numeric or character vector of card labels.")
    }
    if (is.numeric(hand) && (anyNA(hand) || any(!is.finite(hand)))) {
      stop("Number cards in player_hands must be finite and non-missing.")
    }
    hand <- as.character(hand)
    if (anyNA(hand) || any(!hand %in% valid_hand_labels)) {
      stop(
        "Hands may contain number cards 0 through 12, supported score modifiers, ",
        "and one or more second_chance cards."
      )
    }
    if (anyDuplicated(hand[hand %in% number_labels])) {
      stop("A player's hand cannot contain duplicate number cards.")
    }

    hand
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
  known_card_labels <- c(
    number_labels, modifier_labels, "second_chance", "freeze", "flip_three"
  )
  if (anyNA(known_cards) || any(!known_cards %in% known_card_labels)) {
    stop("known_cards contains an unsupported card label.")
  }

  number_deck <- data.frame(
    type = rep("number", 79L),
    value = rep(0:12, times = c(1, 1:12)),
    label = as.character(rep(0:12, times = c(1, 1:12))),
    stringsAsFactors = FALSE
  )
  modifier_deck <- data.frame(
    type = c("x2", rep("additive", 5L)),
    value = c(2, 2, 4, 6, 8, 10),
    label = c("x2", "+2", "+4", "+6", "+8", "+10"),
    stringsAsFactors = FALSE
  )
  action_deck <- data.frame(
    type = rep(c("second_chance", "freeze", "flip_three"), each = 3L),
    value = rep(0, 9L),
    label = rep(c("second_chance", "freeze", "flip_three"), each = 3L),
    stringsAsFactors = FALSE
  )
  cards <- rbind(number_deck, modifier_deck, action_deck)

  for (hand in player_hands) {
    for (card_label in hand) {
      card_position <- match(card_label, cards$label)
      if (is.na(card_position)) {
        stop("The supplied player_hands contain more copies of a card than the deck.")
      }
      cards <- cards[-card_position, , drop = FALSE]
    }
  }
  for (card_label in known_cards) {
    card_position <- match(card_label, cards$label)
    if (is.na(card_position)) {
      stop("player_hands and known_cards contain more copies of a card than the deck.")
    }
    cards <- cards[-card_position, , drop = FALSE]
  }
  if (n_players > nrow(cards)) stop("There are more players than cards available.")

  player_cards <- lapply(player_hands, function(hand) {
    as.numeric(hand[hand %in% number_labels])
  })
  number_cards_drawn <- integer(n_players)
  special_cards_drawn <- integer(n_players)
  second_chance_used <- integer(n_players)
  flip_three_draws <- integer(n_players)
  number_points <- vapply(player_cards, sum, numeric(1))
  additive_labels <- c("+2", "+4", "+6", "+8", "+10")
  additive_points <- vapply(player_hands, function(hand) {
    sum(as.numeric(sub("^\\+", "", hand[hand %in% additive_labels])))
  }, numeric(1))
  has_x2 <- vapply(player_hands, function(hand) "x2" %in% hand, logical(1))
  has_second_chance <- vapply(
    player_hands, function(hand) sum(hand == "second_chance"), integer(1)
  )
  last_card <- rep(NA_character_, n_players)
  starting_points <- unname(player_points)
  points_total <- starting_points
  busted_on <- rep(NA_integer_, n_players)
  stayed_on <- rep(NA_integer_, n_players)
  frozen_on <- rep(NA_integer_, n_players)
  completed_flip7 <- rep(FALSE, n_players)
  active <- rep(TRUE, n_players)
  pending_actions <- list()
  round_over <- FALSE

  current_score <- function(player) {
    starting_points[player] +
      number_points[player] * (if (has_x2[player]) 2 else 1) +
      additive_points[player]
  }
  for (player in seq_len(n_players)) points_total[player] <- current_score(player)

  starts_at_threshold <- strategies == "stop_at_30" & points_total >= 30
  starts_with_high_cards <- strategies == "stop_on_high_card" &
    vapply(player_cards, function(hand) all(10:12 %in% hand), logical(1))
  already_stayed <- starts_at_threshold | starts_with_high_cards
  stayed_on[already_stayed] <- 0L
  active[already_stayed] <- FALSE
  if (any(lengths(player_cards) >= 7L)) {
    stop("A starting hand cannot contain seven number cards; Flip 7 would already have ended the round.")
  }

  cyclic_order <- function(source) {
    ((source - 1L + seq_len(n_players)) %% n_players) + 1L
  }

  next_active_target <- function(source) {
    candidates <- cyclic_order(source)
    opponents <- candidates[candidates != source & active[candidates]]
    if (length(opponents)) return(opponents[1L])
    if (active[source]) return(source)
    NA_integer_
  }

  draw_one <- function(player, turn) {
    position <- sample.int(nrow(cards), 1L)
    card <- cards[position, , drop = FALSE]
    cards <<- cards[-position, , drop = FALSE]
    last_card[player] <<- card$label

    if (card$type == "number") {
      number_cards_drawn[player] <<- number_cards_drawn[player] + 1L
      if (card$value %in% player_cards[[player]]) {
        if (has_second_chance[player] > 0L) {
          has_second_chance[player] <<- has_second_chance[player] - 1L
          second_chance_used[player] <<- second_chance_used[player] + 1L
          return(NULL)
        }
        busted_on[player] <<- turn
        points_total[player] <<- 0
        active[player] <<- FALSE
        return(NULL)
      }
      player_cards[[player]] <<- c(player_cards[[player]], card$value)
      number_points[player] <<- number_points[player] + card$value
    } else {
      special_cards_drawn[player] <<- special_cards_drawn[player] + 1L
      if (card$type == "x2") {
        has_x2[player] <<- TRUE
      } else if (card$type == "additive") {
        additive_points[player] <<- additive_points[player] + card$value
      } else if (card$type == "second_chance") {
        has_second_chance[player] <<- has_second_chance[player] + 1L
      } else if (card$type %in% c("freeze", "flip_three")) {
        pending_actions <<- append(
          pending_actions,
          list(list(type = card$type, source = player))
        )
      }
    }

    points_total[player] <<- current_score(player)
    if (card$type == "number" && length(player_cards[[player]]) == 7L) {
      points_total[player] <<- points_total[player] + 15
      completed_flip7[player] <<- TRUE
      active[] <<- FALSE
      round_over <<- TRUE
    }
    invisible(NULL)
  }

  apply_strategy <- function(player, turn) {
    should_stay <- (
      strategies[player] == "stop_at_30" && points_total[player] >= 30
    ) || (
      strategies[player] == "stop_on_high_card" &&
        all(10:12 %in% player_cards[[player]])
    )
    if (should_stay) {
      stayed_on[player] <<- turn
      active[player] <<- FALSE
    }
  }

  resolve_actions <- function(turn) {
    while (length(pending_actions) > 0L && !round_over) {
      action <- pending_actions[[1L]]
      pending_actions <<- pending_actions[-1L]
      source <- action$source

      if (action$type == "freeze") {
        candidates <- cyclic_order(source)
        opponents <- candidates[candidates != source & active[candidates]]
        if (length(opponents)) {
          top_score <- max(points_total[opponents])
          target <- opponents[which(points_total[opponents] == top_score)[1L]]
          active[target] <<- FALSE
          frozen_on[target] <<- turn
        }
      } else {
        target <- next_active_target(source)
        if (is.na(target)) next
        for (draw_number in seq_len(3L)) {
          if (!active[target] || round_over || nrow(cards) == 0L) break
          flip_three_draws[target] <<- flip_three_draws[target] + 1L
          draw_one(target, turn)
        }
        if (active[target] && !round_over) apply_strategy(target, turn)
      }
    }
  }

  turn <- 0L
  while (any(active) && nrow(cards) > 0L && !round_over) {
    turn <- turn + 1L
    for (player in seq_len(n_players)) {
      if (nrow(cards) == 0L || round_over) break
      if (!active[player]) next
      draw_one(player, turn)
      if (active[player] && !round_over) apply_strategy(player, turn)
      resolve_actions(turn)
    }
  }

  data.frame(
    player = player_names,
    strategy = strategies,
    starting_points = starting_points,
    cards_drawn = number_cards_drawn + special_cards_drawn,
    number_cards_drawn = number_cards_drawn,
    special_cards_drawn = special_cards_drawn,
    last_card = last_card,
    number_points = number_points,
    points_total = points_total,
    busted_on = busted_on,
    stayed_on = stayed_on,
    frozen_on = frozen_on,
    has_x2 = has_x2,
    additive_points = additive_points,
    has_second_chance = has_second_chance,
    second_chance_used = second_chance_used,
    flip_three_draws = flip_three_draws,
    completed_flip7 = completed_flip7,
    row.names = NULL
  )
}
