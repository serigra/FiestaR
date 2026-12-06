# ------------------------------------------------------------------------------

# Symmetric pairing of rows/columns of a square cost matrix: returns, for each
# index, the index of its partner (NA if unpaired). Self-pairs are excluded.
# With an odd number of rows, a dummy node pairs with the one left out.
pair_partners <- function(cost) {
  
  n <- nrow(cost)
  if (n %% 2 == 1) cost <- rbind(cbind(cost, 0), 0)
  diag(cost) <- Inf
  res <- nbpMatching::nonbimatch(nbpMatching::distancematrix(cost))$matches
  partner <- integer(nrow(cost))
  partner[res$Group1.Row] <- res$Group2.Row
  partner[res$Group2.Row] <- res$Group1.Row
  partner <- partner[seq_len(n)]
  partner[partner > n] <- NA_integer_
  partner

}

# ------------------------------------------------------------------------------

#' Find best match and anti-match pairs based on trait similarity
#'
#' Each observation in \code{data} is paired with exactly one other observation
#' as its "match" (closest pair) and exactly one other observation as its
#' "anti-match" (most dissimilar pair), based on Euclidean distance computed
#' over a set of numeric trait columns. Pairs are symmetric: if A is matched to
#' B, then B is matched to A. Matches minimise the total distance across all
#' pairs, and anti-matches maximise it, using minimum-weight perfect matching
#' on a non-bipartite graph (\code{nbpMatching::nonbimatch}). Observations are
#' never paired with themselves.
#'
#' @param data A data frame containing at least a \code{name} column (used as
#'   the unique identifier for each observation) and the columns listed in
#'   \code{trait_names}.
#' @param trait_names A character vector of column names in \code{data} to be
#'   used for computing Euclidean distances between observations.
#' @param keep_traits Logical. If \code{TRUE} (default), the trait columns
#'   listed in \code{trait_names} are kept in the output. If \code{FALSE}, they
#'   are removed.
#'
#' @return A data frame with one row per observation in \code{data}, with the
#'   trait columns kept or removed depending on \code{keep_traits}, augmented
#'   with the following columns:
#'   \describe{
#'     \item{match}{\code{name} of the paired observation with the minimum
#'       total distance.}
#'     \item{match_distance}{Euclidean distance to the matched observation.}
#'     \item{antimatch}{\code{name} of the paired observation with the maximum
#'       total distance.}
#'     \item{antimatch_distance}{Euclidean distance to the anti-matched
#'       observation.}
#'   }
#'   If \code{data} has an uneven number of rows, a warning is issued. One
#'   observation has no match and gets \code{NA} in \code{match} and
#'   \code{match_distance}, and one observation (possibly a different one) has
#'   no anti-match and gets \code{NA} in \code{antimatch} and
#'   \code{antimatch_distance}.
#'
#' @examples
#' \dontrun{
#' get_match_antimatch(data = my_data, trait_names = c("trait1", "trait2"))
#' }
#'
#' @importFrom rlang .data
#' @export

get_match_antimatch <- function(data,
                                trait_names,
                                keep_traits = TRUE){

  # 1. Check input data and trait names ----------------------------------------
  
  name_col <- which(tolower(names(data)) == "name")

  if (length(name_col) == 0) {
    stop("`data` must contain a 'name' column (case-insensitive).")
  }

  names(data)[name_col] <- "name"

  if (!all(trait_names %in% names(data))) {
    stop("The following trait_names are not part of the data: ",
        paste(setdiff(trait_names, names(data)), collapse = ", "))
  }

  n <- nrow(data)
  if (n %% 2 != 0) {
    warning("`data` contains an uneven number of names (", n, "). ",
            "One name cannot be paired and will have NA in `match` and `antimatch`.")
  }

  scores <- as.matrix(data[, trait_names])

  # 2. Euclidean distance matrix -----------------------------------------------

  # Build with dimnames in one step; assigning dimnames after as.matrix() can
  # produce an ALTREP wrapper that errors on arithmetic (REFCNT on locked WRAPPER)
  dist_mat <- matrix(as.numeric(as.matrix(stats::dist(scores, method = "euclidean"))),
                     nrow = nrow(scores),
                     dimnames = list(data$name, data$name))

  # 3. Best MATCH partners (minimum total distance, perfect matching) ----------

  match_idx <- pair_partners(dist_mat)

  # 4. Anti-MATCH partners (maximum total distance, perfect matching) ----------
  # Minimising (max - distance) is equivalent to maximising distance

  anti_idx <- pair_partners(max(dist_mat) - dist_mat)

  # 5. Results ------------------------------------------------------------------

  rows <- seq_len(n)
  d_out <-
    data |>
    dplyr::mutate(
      match              = data$name[match_idx],
      match_distance     = ifelse(is.na(match_idx), NA_real_, dist_mat[cbind(rows, match_idx)]),
      antimatch          = data$name[anti_idx],
      antimatch_distance = ifelse(is.na(anti_idx), NA_real_, dist_mat[cbind(rows, anti_idx)])
    )

  if (!keep_traits) {
    d_out <- dplyr::select(d_out, -dplyr::all_of(trait_names))
  }

  return(d_out)

}



