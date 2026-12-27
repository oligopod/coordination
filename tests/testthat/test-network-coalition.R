test_that("joint pricing identifies product IDs and counts each participating firm once", {
  for (demand in c("logit", "logit_nests", "ces", "ces_nests")) {
    rule <- antitrust::network_model(coalition_spec(demand, c("a", "b", "c")))
    expect_identical(rule$supply, "bertrand")
    expect_identical(rule$demand, demand)
    id <- c("c", "d", "a", "b")
    owner <- c("B", "C", "A", "A")
    pool <- c("coalition", "other", "coalition", "coalition")
    target <- outer(pool, pool, "==") * 1
    expect_equal(unname(rule$weights(owner, id)), target)
    expect_equal(unname(rule$weights(c("A", "C", "A", "A"), id)), target)
    expect_error(rule$weights(c("B", "B", "A", "A"), id), "every product")
    expect_error(rule$weights(owner, c("c", "d", "a", "e")), "Unknown coalition product ID")
  }
})

test_that("invalid coalitions fail before a price solve", {
  for (members in list("a", c("a", ""), c("a", " "), c("a", "a"), 1:2,
                       c("a", NA_character_), matrix(c("a", "b"))))
    expect_error(coalition_spec(coalition = members), "product IDs")
  expect_error(coalition_spec("linear", letters[1:2]), "Choose")
  stale <- coalition_spec(coalition = letters[1:2])
  stale$coalition <- 1:2
  expect_error(antitrust::network_model(stale), "product IDs")
})
