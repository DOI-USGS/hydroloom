# Name similarity kernel (SPEC G-16, K-6; algorithms/disambiguate_indexes.md,
# Signature). The Python kernel hydroloom._kernels.string.string_score has the
# same signature:
#
#   a  character (n): one side of each of n name pairs, already normalized.
#   b  character (n): the other side, pairwise with a, already normalized.
#
# Returns double (n): for pair i, 1 - d / max(nchar(a[i]), nchar(b[i])), where
# d is the unit-cost Levenshtein distance between a[i] and b[i] counted in
# characters (utils::adist() default costs), and 0 where either name is empty.
# A missing name is the caller's to make empty; the kernel holds no tie rule.
#' @importFrom utils adist
#' @noRd
string_score <- function(a, b) {

  a <- as.character(a)
  b <- as.character(b)

  la <- nchar(a, type = "chars")
  lb <- nchar(b, type = "chars")

  score <- double(length(a))

  both <- which(la > 0 & lb > 0)

  d <- vapply(both, function(i) as.double(adist(a[i], b[i])), 0)

  score[both] <- 1 - d / pmax(la[both], lb[both])

  score
}
