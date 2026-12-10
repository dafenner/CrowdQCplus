library(data.table)
library(CrowdQCplus)

test_that("padding keeps time-varying columns and fills station metadata", {
  t0 <- as.POSIXct("2020-01-01 00:00", tz = "UTC")
  d <- data.table(
    p_id = rep(c("a", "b"), each = 4),
    time = rep(t0 + 3600 * c(0, 1, 3, 4), 2),
    ta = c(1, 2, 4, 5, 10, 20, 40, 50),
    rh = c(90, 80, 70, 60, 50, 51, 52, 53),
    lon = rep(c(8, 9), each = 4),
    lat = rep(c(49, 50), each = 4)
  )[-8] # station b misses the last time step

  res <- cqcp_padding(d, quiet = TRUE)

  expect_setequal(colnames(res), c("p_id", "time", "ta", "rh", "lon", "lat"))
  expect_identical(nrow(res), 10L)
  # time-varying column keeps its values and is NA where padded
  expect_identical(res$rh, c(90, 80, NA, 70, 60, 50, 51, NA, 52, NA))
  expect_identical(res$ta, c(1, 2, NA, 4, 5, 10, 20, NA, 40, NA))
  # station metadata is filled into padded time steps
  expect_identical(res$lon, rep(c(8, 9), each = 5))
  expect_identical(res$lat, rep(c(49, 50), each = 5))
})

test_that("padding sets a humidity column to NA on missing times instead of keeping the first value", {
  t0 <- as.POSIXct("2023-05-01 00:00", tz = "UTC")
  d <- data.table(
    p_id = rep(c("s1", "s2"), each = 3),
    time = c(t0 + 3600 * c(0, 2, 3), t0 + 3600 * c(0, 1, 3)),
    ta = c(15, 16, 17, 20, 21, 22),
    humidity = c(92, 85, 78, 60, 65, 70),
    lon = rep(c(13.39, 13.40), each = 3),
    lat = rep(c(52.51, 52.52), each = 3),
    z = rep(c(34, 48), each = 3)
  )

  res <- cqcp_padding(d, quiet = TRUE)

  # s1 misses 01:00, s2 misses 02:00 -> padded humidity must be NA there
  expect_true(is.na(res[p_id == "s1" & time == t0 + 3600, humidity]))
  expect_true(is.na(res[p_id == "s2" & time == t0 + 2 * 3600, humidity]))
  # observed humidity is kept per time step, not replaced by the first value
  expect_identical(res[p_id == "s1", humidity], c(92, NA, 85, 78))
  expect_identical(res[p_id == "s2", humidity], c(60, 65, NA, 70))
  # padded rows of ta are NA as well
  expect_identical(res[p_id == "s1", ta], c(15, NA, 16, 17))
  # station metadata (z, lon, lat) is filled into padded time steps
  expect_identical(res[p_id == "s1", z], rep(34, 4))
  expect_identical(res[p_id == "s2", z], rep(48, 4))
  expect_identical(res[p_id == "s1", lon], rep(13.39, 4))
  expect_identical(res[p_id == "s2", lat], rep(52.52, 4))
})
