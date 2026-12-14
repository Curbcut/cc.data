## Toy area "A": square around (0.5, 0.5). Area "B": square around (2.5, 0.5).
toy_geo <- function() {
  sq <- function(x0) {
    sf::st_polygon(list(rbind(c(x0, 0), c(x0 + 1, 0), c(x0 + 1, 1),
                              c(x0, 1), c(x0, 0))))
  }
  sf::st_sf(id = c("A", "B"), geometry = sf::st_sfc(sq(0), sq(2), crs = 4326))
}

test_that("poi_data() carries counts through quiet years", {
  poi <- data.frame(
    LONGITUDE    = c(0.5, 0.5, 0.5, 2.5),
    LATITUDE     = 0.5,
    DATE_CREATED = c("2010-03-01", "2010-06-01", "2013-01-01", "2012-05-01"),
    DATE_CLOSED  = c(NA, "2014-02-01", NA, NA)
  )

  out <- poi_data(poi, toy_geo())
  out <- out[order(out$id), ]
  years <- paste0("point_of_interest_", 2010:2014)

  expect_equal(names(out), c("id", years))
  ## A: 2 open in 2010, quiet 2011-2012, +1 in 2013, -1 in 2014.
  expect_equal(unlist(out[out$id == "A", years], use.names = FALSE),
               c(2, 2, 2, 3, 2))
  ## B: 0 before its first POI in 2012, then carried to the last year.
  expect_equal(unlist(out[out$id == "B", years], use.names = FALSE),
               c(0, 0, 1, 1, 1))
})

test_that("poi_data() carries counts per category", {
  poi <- data.frame(
    LONGITUDE    = 0.5,
    LATITUDE     = 0.5,
    DATE_CREATED = c("2010-01-01", "2012-01-01"),
    DATE_CLOSED  = NA,
    category     = c("food", "health")
  )

  out <- poi_data(poi, toy_geo(), categorize = TRUE)
  out <- out[order(out$category), ]
  years <- paste0("point_of_interest_", 2010:2012)

  expect_equal(nrow(out), 2)
  expect_equal(unlist(out[out$category == "food", years], use.names = FALSE),
               c(1, 1, 1))
  expect_equal(unlist(out[out$category == "health", years], use.names = FALSE),
               c(0, 0, 1))
})
