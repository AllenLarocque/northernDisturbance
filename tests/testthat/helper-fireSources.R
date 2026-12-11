# The shipped sources with the annual fire history (layer 109) covering 1900 to
# the current year, for fixtures whose fire features carry source
# "ecccFireHistory". The shipped coverage is empty until read from the live layer.
fireTestSources <- function() {
  s <- data.table::copy(registry("sources"))
  s[sourceKey == "ecccFireHistory",
    `:=`(coverageStart = 1900, coverageEnd = as.numeric(format(Sys.Date(), "%Y")))]
  s
}
