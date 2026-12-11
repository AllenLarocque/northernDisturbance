# Registered random-number streams. A stream's seed is derived from the run
# seed, so each sampler has its own reproducible stream. Codes are 1 to 99.
streamCodes <- function() c(zoi = 1L, accessBand = 2L)

#' Seed of a named random-number stream
#'
#' Project samplers draw from named streams so that adding or removing one
#' sampler does not change another's draws. The seed is
#' `runSeed * 100 + code`, with the codes registered here: `zoi` is 1 and
#' `accessBand` is 2.
#'
#' @param runSeed A single whole, non-negative run seed.
#' @param stream A registered stream name (`zoi` or `accessBand`).
#' @return An integer seed. Stops on an unknown stream, on a `runSeed` that is
#'   not a single whole non-negative number, or when the result is above
#'   `.Machine$integer.max`.
#' @export
streamSeed <- function(runSeed, stream) {
  codes <- streamCodes()
  if (length(stream) != 1L || !is.character(stream) || !stream %in% names(codes)) {
    stop("streamSeed: unknown stream ", paste(format(stream), collapse = ", "),
         "; one of ", paste(names(codes), collapse = ", "), call. = FALSE)
  }
  if (!is.numeric(runSeed) || length(runSeed) != 1L || !is.finite(runSeed) ||
      runSeed < 0 || runSeed != round(runSeed)) {
    stop("streamSeed: runSeed must be a single whole non-negative number", call. = FALSE)
  }
  seed <- runSeed * 100 + codes[[stream]]
  if (seed > .Machine$integer.max) {
    stop("streamSeed: the seed ", format(seed, scientific = FALSE),
         " is above the largest integer (", .Machine$integer.max, ")", call. = FALSE)
  }
  as.integer(seed)
}

#' Evaluate an expression on a seeded stream
#'
#' Sets `seed`, evaluates `expr`, and puts the global random number state back
#' as it was (removed if it did not exist), so the caller's stream is
#' untouched.
#'
#' @param seed A single seed for [set.seed()], usually from [streamSeed()].
#' @param expr An expression to evaluate once the seed is set.
#' @return The value of `expr`.
#' @export
withStream <- function(seed, expr) {
  stopifnot(length(seed) == 1L, !is.na(seed))
  env <- globalenv()
  had <- exists(".Random.seed", envir = env, inherits = FALSE)
  if (had) old <- get(".Random.seed", envir = env, inherits = FALSE)
  on.exit({
    if (had) {
      assign(".Random.seed", old, envir = env)
    } else if (exists(".Random.seed", envir = env, inherits = FALSE)) {
      rm(".Random.seed", envir = env)
    }
  }, add = TRUE)
  set.seed(seed)
  expr
}
