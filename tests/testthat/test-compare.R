
test_that("comparisons use the real length of a transition day", {
  for (tz in c("America/New_York", "Australia/Lord_Howe")) {
    for (day in c("2024-03-10", "2024-11-03", "2024-04-07", "2024-10-06", "2024-06-01")) {
      end <- as.POSIXct(format(as.Date(day) + 1), tz = tz)
      x <- date(day, tz = tz)
      expect_true(x < datetime(format(end + 1800), tz = tz))
      expect_false(x < datetime(format(end - 1800), tz = tz))
    }
  }
})
