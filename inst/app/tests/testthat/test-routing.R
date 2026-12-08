# Accumulated flow must equal each catchment's own volume plus everything upstream.
independent_accumulation <- function(links, flw) {
  sapply(flw$WS_ID, function(id) sum(flw$flwTot[flw$WS_ID %in% rwassi_routing_upstream(id, links)]))
}

testthat::test_that("accumulated flow matches an independent upstream sum", {
  set.seed(3)
  n <- 300; ids <- sample(1e9:(1e9 + 1e6), n)
  parent <- c(NA, sapply(2:n, function(i) ids[sample.int(i - 1, 1)]))
  links <- rwassi_routing_links(data.frame(FROM = ids[-1], TO = parent[-1])[sample(n - 1), ])
  flw <- data.frame(WS_ID = ids, flwTot = runif(n, 1, 100))
  testthat::expect_equal(hrurouting(flw, f_stream_level_pete(links)), independent_accumulation(links, flw),
                         tolerance = 1e-12)
  two_outlets <- data.frame(FROM = c(1, 2, 3, 4), TO = c(2, 9, 4, 8))
  flw <- data.frame(WS_ID = c(1, 2, 3, 4, 8, 9), flwTot = c(1, 2, 4, 8, 16, 32))
  testthat::expect_equal(hrurouting(flw, f_stream_level_pete(two_outlets)), c(1, 3, 4, 12, 28, 35))
})

testthat::test_that("networks deeper than 500 links are fully levelled", {
  links <- data.frame(FROM = 1:800, TO = 2:801)
  levels <- f_stream_level_pete(links)
  testthat::expect_false(anyNA(levels$LEVEL))
  testthat::expect_identical(max(levels$LEVEL), 800L)
  flw <- data.frame(WS_ID = 1:801, flwTot = 1)
  testthat::expect_identical(hrurouting(flw, levels)[801], 801)
  testthat::expect_length(f_upstreamHUCs(801, levels), 800)
})

testthat::test_that("routing tables accept TO = 0 outlets and reject unusable rows", {
  links <- rwassi_routing_links(data.frame(FROM = c(1, 2, 3), TO = c(3, 3, 0)))
  testthat::expect_identical(links, data.frame(FROM = c(1, 2), TO = c(3, 3)))
  testthat::expect_error(rwassi_routing_links(data.frame(FROM = c(1, 1), TO = c(2, 3))), "each FROM listed once")
  testthat::expect_error(rwassi_routing_links(data.frame(FROM = c("a", "b"), TO = c(3, 3))), "positive whole numbers")
  testthat::expect_error(rwassi_routing_links(data.frame(FROM = c(1, 2), TO = c(2, 1))), "cycle")
})

testthat::test_that("routing is checked against the catchment table before a run", {
  links <- data.frame(FROM = c(1, 2, 3, 4, 5, 99), TO = c(4, 5, 6, 6, 6, 6))
  testthat::expect_error(rwassi_check_routing_domain(links, 1:6, 6), "lists WS_ID 99 upstream")
  testthat::expect_error(rwassi_check_routing_domain(links, 1:6, 1:6), "lists WS_ID 99 upstream")
  # A missing catchment that does not drain into the simulated ones is irrelevant.
  testthat::expect_length(rwassi_check_routing_domain(links, 1:6, 4), 0)
  unrouted <- rwassi_check_routing_domain(links[links$FROM != 3, ][-5, ], 1:6, 6)
  testthat::expect_match(unrouted, "not in the routing table: WS_ID 3[.]")
})
