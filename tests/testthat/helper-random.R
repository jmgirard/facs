# Random codings for comparing the vectorized code with the reference copies
random_codings <- function(n, seed = 1) {
  withr_seed <- function(code) {
    old <- if (exists(".Random.seed", globalenv())) get(".Random.seed", globalenv())
    on.exit(if (!is.null(old)) assign(".Random.seed", old, globalenv()))
    set.seed(seed)
    code
  }
  withr_seed({
    singles <- c(
      "1", "2", "4", "5", "6", "7", "9", "10", "12", "14", "15", "17", "20",
      "23", "24", "25", "26", "43", "45", "51", "53", "61", "70", "71", "72",
      "73", "74", "50", "80"
    )
    prefixes <- c("", "", "", "L", "R", "U", "A", "S", "T", "B")
    suffixes <- c("", "", "A", "B", "C", "D", "E")
    out <- character(n)
    for (i in seq_len(n)) {
      k <- sample(0:5, 1)
      if (k == 0) {
        out[i] <- sample(c(NA, "0", "0+50"), 1)
        next
      }
      codes <- sample(singles, k)
      out[i] <- paste0(
        sample(prefixes, k, TRUE), codes, sample(suffixes, k, TRUE),
        collapse = "+"
      )
    }
    out
  })
}
