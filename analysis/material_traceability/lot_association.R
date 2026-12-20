# Section 3.5: a descriptive lot association, separate from the verified-rate cohort.
partial_rank <- function(rate, observed, expected) {
  ok <- is.finite(rate) & is.finite(observed) & is.finite(expected)
  x <- rate[ok]
  y <- observed[ok]
  z <- expected[ok]
  if (length(x) < 10 || length(unique(x)) < 3 || length(unique(y)) < 3 ||
      length(unique(z)) < 2) return(NA_real_)
  # rank() uses average ranks for ties.
  cor(residuals(lm(rank(x) ~ rank(z))), residuals(lm(rank(y) ~ rank(z))))
}

weighted_group_sum <- function(x, index, n) {
  totals <- rowsum(x, index, reorder = TRUE)
  result <- numeric(n)
  result[as.integer(rownames(totals))] <- totals[, 1]
  result
}

lot_association <- function(batches, edges, coverage, lot_draws = 2000L, joint_draws = 1200L) {
  stopifnot(!anyNA(batches$id), !anyDuplicated(batches$id),
            !anyNA(batches$mes_production_date), !anyNA(edges$lot),
            !anyDuplicated(edges[c("id", "lot")]), all(is.finite(edges$value)),
            all(batches$disintegration_issue %in% 0:1))
  # Preserve source order via ordered anonymous keys for exact seeded replay.
  batches <- batches[order(batches$id, method = "radix"), ]
  y <- batches$disintegration_issue
  m <- as.integer(factor(format(as.Date(batches$mes_production_date), "%Y-%m")))
  groups <- split(seq_along(y), m)
  stopifnot(!anyNA(m))
  lot <- sort(unique(edges$lot), method = "radix")
  u <- match(edges$lot, lot)
  d <- match(edges$id, batches$id)
  n <- length(lot)
  stopifnot(n >= 10, !anyNA(d))
  rate <- edges$value[match(lot, edges$lot)]
  stopifnot(all(edges$value == rate[u]))

  # Every finished batch contributes to its monthly background, including
  # batches without a recorded rate. Remove one copy of the focal outcome.
  background <- function(w) {
    size <- weighted_group_sum(w, m, length(groups))[m]
    count <- weighted_group_sum(w * y, m, length(groups))[m]
    ifelse(size > 1, (count - y) / (size - 1), count)
  }
  base <- background(rep(1, length(y)))
  at_lot <- function(x) as.numeric(tapply(x[d], u, mean))
  observed <- at_lot(y)
  expected <- at_lot(base)
  point <- partial_rank(rate, observed, expected)
  if (!is.finite(point)) stop("Insufficient variation for a partial rank correlation")

  set.seed(20260823 + 300 + 6)
  simple <- replicate(lot_draws, {
    i <- sample.int(n, n, replace = TRUE)
    partial_rank(rate[i], observed[i], expected[i])
  })

  sizes <- coverage$lots[match(c("extract", "chenpi", "yam"), coverage$material)]
  stopifnot(all(sizes > 0), sizes[3] == n)
  set.seed(20260924)
  joint <- replicate(joint_draws, {
    sample_ids <- unlist(lapply(groups, function(g) {
      g[sample.int(length(g), length(g), replace = TRUE)]
    }), use.names = FALSE)
    # The joint study resampled extract, Chenpi and yam in this order.
    draws <- lapply(sizes, function(k) sample.int(k, k, replace = TRUE))
    i <- draws[[3]]
    w <- tabulate(sample_ids, nbins = length(y))
    # One common batch weight for all incident links, never an independent edge draw.
    denom <- weighted_group_sum(w[d], u, n)
    average <- function(x) weighted_group_sum(w[d] * x[d], u, n) / denom
    partial_rank(rate[i], average(y)[i], average(background(w))[i])
  })
  interval <- function(v) quantile(v, c(.025, .975), na.rm = TRUE, names = FALSE)
  a <- interval(simple)
  b <- interval(joint)
  data.frame(lots = n, batches = length(unique(d)), links = nrow(edges), partial_spearman = point,
             lot_lo = a[1], lot_hi = a[2], two_way_lo = b[1], two_way_hi = b[2])
}

if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  if (length(args) != 3L) stop("Usage: Rscript lot_association.R batches.csv screen_dir result.csv")
  if (file.exists(args[3])) stop("Output already exists")
  batches <- read.csv(args[1], colClasses = c(id = "character"))
  edges <- read.csv(file.path(args[2], "yam_links.csv"), colClasses = c(id = "character", lot = "character"))
  coverage <- read.csv(file.path(args[2], "coverage.csv"))
  write.csv(lot_association(batches, edges, coverage), args[3], row.names = FALSE)
}
