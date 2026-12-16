# Point-to-line projection kernel (SPEC G-6, K-6;
# algorithms/index_points_to_lines.md, Signature). The Python kernel
# hydroloom._kernels.geom.project_point_to_line has the same signature:
#
#   point_xy    float64 (n, 2): the point of each of n point-line pairs.
#   line_xy     float64 (m, 2): the vertices of each pair's line, in digitized
#               order, the pairs' lines one after another.
#   line_start  int64 (n + 1): 0-based offsets into line_xy; pair i's line is
#               rows line_start[i] to line_start[i + 1] - 1 (0-based), and
#               line_start[n] is m. R passes double and the kernel casts.
#
# Returns list(distance, fraction), each float64 (n): the distance from each
# point to the nearest point of its line, and that nearest point's distance
# along the line from its first vertex as a fraction of the line's length.
# Per segment a-b the scalar projection t = dot(p - a, b - a) / |b - a|^2 is
# clamped to [0, 1] (t = 0 where |b - a| = 0); the segment with the smallest
# squared distance wins, the first in digitized order on a tie. A projection
# onto the first vertex has fraction 0 and onto the last fraction 1, exactly.
# A line of zero length has fraction NaN. A line of one vertex is a
# zero-length line.
#' @importFrom data.table data.table
#' @noRd
project_point_to_line <- function(point_xy, line_xy, line_start) {

  point_xy <- matrix(as.double(point_xy), ncol = 2)
  line_xy <- matrix(as.double(line_xy), ncol = 2)
  line_start <- as.double(line_start)

  n <- nrow(point_xy)

  if (n == 0) return(list(distance = double(), fraction = double()))

  first <- line_start[-(n + 1)] + 1
  last <- line_start[-1]
  n_vertex <- last - first + 1
  n_seg <- pmax(n_vertex - 1, 1)

  pair <- rep(seq_len(n), n_seg)
  a <- first[pair] + sequence(n_seg) - 1
  b <- pmin(a + 1, last[pair])

  ax <- line_xy[a, 1]
  ay <- line_xy[a, 2]
  dx <- line_xy[b, 1] - ax
  dy <- line_xy[b, 2] - ay
  px <- point_xy[pair, 1]
  py <- point_xy[pair, 2]

  l2 <- dx^2 + dy^2
  t <- ifelse(l2 > 0, ((px - ax) * dx + (py - ay) * dy) / l2, 0)
  t <- pmin(pmax(t, 0), 1)

  d2 <- (px - (ax + t * dx))^2 + (py - (ay + t * dy))^2

  # before is the running length through the previous segment, so a
  # projection onto the last vertex has fraction exactly 1 and onto the first
  # exactly 0 (SPEC G-9 boundary rule in point_to_line_index)
  seg_len <- sqrt(l2)
  seg_end <- unname(stats::ave(seg_len, pair, FUN = cumsum))
  before <- unname(stats::ave(seg_len, pair, FUN = function(s) c(0, cumsum(s)[-length(s)])))
  total <- seg_end[cumsum(n_seg)]

  seg <- data.table(i = seq_along(d2), pair = pair, d2 = d2)
  win <- seg[, list(i = .SD$i[which.min(.SD$d2)]), by = "pair"]
  win <- win$i[order(win$pair)]

  # where the projection is the end of the winning segment, the running
  # length through it: before plus the segment's length can differ from that
  # sum in the last place, which gave a fraction just above 1 at a last vertex
  through <- ifelse(t[win] == 1, seg_end[win], before[win] + t[win] * seg_len[win])

  list(distance = sqrt(d2[win]),
    fraction = pmin(through / total, 1))
}
