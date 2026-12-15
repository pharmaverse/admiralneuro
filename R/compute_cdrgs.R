#' Compute Clinical Dementia Rating Global Score
#'
#' Computes the Clinical Dementia Rating (CDR) Global Score from the six CDR box
#' scores using the Washington University scoring rules (Morris, 1993).
#'
#' @md
#'
#' @param memory Memory box score
#'
#'   A numeric vector is expected. Each value must be one of 0, 0.5, 1, 2, 3 or `NA`.
#'
#' @permitted a numeric vector with values 0, 0.5, 1, 2, 3 or `NA`
#'
#' @param orientation Orientation box score
#'
#'   A numeric vector of the same length as `memory` is expected. Each value must be
#'   one of 0, 0.5, 1, 2, 3 or `NA`.
#'
#' @permitted a numeric vector with values 0, 0.5, 1, 2, 3 or `NA`
#'
#' @param judgment Judgment and Problem Solving box score
#'
#'   A numeric vector of the same length as `memory` is expected. Each value must be
#'   one of 0, 0.5, 1, 2, 3 or `NA`.
#'
#' @permitted a numeric vector with values 0, 0.5, 1, 2, 3 or `NA`
#'
#' @param community Community Affairs box score
#'
#'   A numeric vector of the same length as `memory` is expected. Each value must be
#'   one of 0, 0.5, 1, 2, 3 or `NA`.
#'
#' @permitted a numeric vector with values 0, 0.5, 1, 2, 3 or `NA`
#'
#' @param home Home and Hobbies box score
#'
#'   A numeric vector of the same length as `memory` is expected. Each value must be
#'   one of 0, 0.5, 1, 2, 3 or `NA`.
#'
#' @permitted a numeric vector with values 0, 0.5, 1, 2, 3 or `NA`
#'
#' @param personal_care Personal Care box score
#'
#'   A numeric vector of the same length as `memory` is expected. Each value must be
#'   one of 0, 1, 2, 3 or `NA` (Personal Care has no 0.5 rating).
#'
#' @permitted a numeric vector with values 0, 1, 2, 3 or `NA`
#'
#' @details
#' Memory (M) is the primary category. Orientation, Judgment and Problem Solving,
#' Community Affairs, Home and Hobbies, and Personal Care are the five secondary
#' categories (S). The Global Score is derived as follows:
#'
#' * **M = 0:** the Global Score is 0.5 if two or more secondary categories are
#'   0.5 or greater; otherwise it is 0.
#' * **M = 0.5:** the Global Score is 1 if three or more secondary categories are
#'   1 or greater; otherwise it is 0.5. It cannot be 0.
#' * **M >= 1:**
#'   * If three or more secondary categories equal M, the Global Score is M.
#'   * If three or more secondary categories lie on one side of M (all greater or
#'     all less), the Global Score is the most frequent score among them. Ties are
#'     resolved by taking the score closest to M.
#'   * If three secondary categories lie on one side of M and two on the other,
#'     the Global Score is M.
#'   * Otherwise (no more than two secondary categories on either side of M), the
#'     Global Score is M.
#'   * The Global Score cannot be 0; it is set to 0.5 when the rules above give 0.
#'
#' If any of the six box scores is missing, the Global Score is `NA`.
#'
#' These rules follow the CDR Scoring Rules published by the Knight Alzheimer
#' Disease Research Center (ADRC), \url{https://knightadrc.wustl.edu}, and
#' Morris (1993) \doi{10.1212/WNL.43.11.2412-a}. Results should be checked
#' against the Knight ADRC's online CDR scoring algorithm for any study use.
#'
#' @return A numeric vector of CDR Global Scores, the same length as the inputs.
#'
#' @keywords com_bds_findings
#' @family com_bds_findings
#'
#' @export
#'
#' @examplesx
#' @caption Single assessment
#' @info Memory is rated 2 and four secondary categories lie below it, so the
#' Global Score is the most frequent of those (1):
#' @code compute_cdrgs(
#'   memory = 2,
#'   orientation = 2,
#'   judgment = 1,
#'   community = 1,
#'   home = 1,
#'   personal_care = 1
#' )
#'
#' @caption Several assessments at once
#' @info Vectors of box scores, as passed by `admiral::derive_param_computed()`:
#' @code compute_cdrgs(
#'   memory = c(0, 0.5, 3),
#'   orientation = c(0.5, 1, 3),
#'   judgment = c(0.5, 1, 3),
#'   community = c(0, 1, 3),
#'   home = c(0, 0.5, 2),
#'   personal_care = c(0, 0, 1)
#' )
compute_cdrgs <- function(memory,
                          orientation,
                          judgment,
                          community,
                          home,
                          personal_care) {
  boxes <- list(
    memory = memory,
    orientation = orientation,
    judgment = judgment,
    community = community,
    home = home,
    personal_care = personal_care
  )

  # Input checks ----
  for (arg in names(boxes)) {
    assert_numeric_vector(boxes[[arg]], arg_name = arg)
  }

  lengths <- vapply(boxes, length, integer(1))
  if (length(unique(lengths)) != 1) {
    cli_abort(
      "All box score arguments must have the same length. Found lengths: {.val {lengths}}."
    )
  }

  allowed <- c(0, 0.5, 1, 2, 3)
  for (arg in names(boxes)) {
    values <- boxes[[arg]]
    invalid <- !is.na(values) & !(values %in% allowed)
    if (any(invalid)) {
      cli_abort(paste(
        "{.arg {arg}} must contain only 0, 0.5, 1, 2, 3 or NA.",
        "Found: {.val {unique(values[invalid])}}."
      ))
    }
  }

  if (any(personal_care %in% 0.5)) {
    cli_abort("{.arg personal_care} cannot be 0.5. Personal Care is rated 0, 1, 2 or 3.")
  }

  # Derivation ----
  vapply(
    seq_along(memory),
    function(i) {
      cdrgs_single(
        m = memory[i],
        s = c(orientation[i], judgment[i], community[i], home[i], personal_care[i])
      )
    },
    numeric(1)
  )
}

#' Global Score for One Assessment
#'
#' @param m Memory box score (numeric scalar)
#' @param s The five secondary box scores (numeric vector of length 5)
#'
#' @return A numeric scalar.
#'
#' @keywords internal
#' @noRd
cdrgs_single <- function(m, s) {
  if (is.na(m) || anyNA(s)) {
    return(NA_real_)
  }
  if (m == 0) {
    return(if (sum(s >= 0.5) >= 2) 0.5 else 0)
  }
  if (m == 0.5) {
    return(if (sum(s >= 1) >= 3) 1 else 0.5)
  }
  cdrgs_memory_impaired(m, s)
}

#' Global Score When Memory Is 1 or Greater
#'
#' @param m Memory box score (1, 2 or 3)
#' @param s The five secondary box scores
#'
#' @return A numeric scalar.
#'
#' @keywords internal
#' @noRd
cdrgs_memory_impaired <- function(m, s) {
  # Three or more secondary boxes equal to Memory
  if (sum(s == m) >= 3) {
    return(m)
  }

  n_above <- sum(s > m)
  n_below <- sum(s < m)

  # No more than two on either side, or a three-two split: Global Score = Memory
  if (max(n_above, n_below) < 3 || min(n_above, n_below) == 2) {
    return(m)
  }

  # Three or more on one side: most frequent score on that side
  side <- if (n_above >= 3) s[s > m] else s[s < m]

  # Global Score cannot be 0 when Memory is 1 or greater
  max(closest_mode(side, m), 0.5)
}

#' Most Frequent Value, Ties Resolved by Closeness to a Reference
#'
#' @param x Numeric vector
#' @param ref Reference value used to break ties
#'
#' @return A numeric scalar.
#'
#' @keywords internal
#' @noRd
closest_mode <- function(x, ref) {
  counts <- table(x)
  modal <- as.numeric(names(counts)[counts == max(counts)])
  modal[which.min(abs(modal - ref))]
}
