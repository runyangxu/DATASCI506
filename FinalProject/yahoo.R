library(quantmod)

symbols <- c("SPY", "QQQ", "IWM", "TLT", "GLD")

for (s in symbols) {
  tryCatch({
    x <- getSymbols(
      s,
      src = "yahoo",
      from = "2015-01-01",
      to = "2026-01-01",
      auto.assign = FALSE
    )
    cat(s, ":", nrow(x), "rows\n")
  }, error = function(e) {
    cat(s, ": FAILED\n")
  })
}

x <- getSymbols("SPY", src = "yahoo",
                from = "2015-01-01",
                to = "2026-01-01",
                auto.assign = FALSE)

start(x)
end(x)
nrow(x)
head(x, 2)
tail(x, 2)