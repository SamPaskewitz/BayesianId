data("penguins")
penguins = penguins |> mutate(across(c("bill_len", "flipper_len"), ~ scale(.x, scale = FALSE, center = TRUE)))

# ~ f + x (factor and numeric predictor)
lm1 = lm(body_mass ~ island + flipper_len,
             data = na.omit(penguins))
bma1 = bma(lm1)

test_that("summary runs with ~ f + x and type = 'dir_probs'", {
  expect_no_error(summary(bma1, type = 'dir_probs'))
})

test_that("summary runs with ~ f + x and type = 'dir_odds'", {
  expect_no_error(summary(bma1, type = 'dir_odds'))
})

test_that("summary runs with ~ f + x and type = 'term_probs'", {
  expect_no_error(summary(bma1, type = 'term_probs'))
})

test_that("summary runs with ~ f + x and type = 'term_odds'", {
  expect_no_error(summary(bma1, type = 'term_odds'))
})

test_that("summary runs with ~ f + x and type = 'term_bfs'", {
  expect_no_error(summary(bma1, type = 'term_bfs'))
})

test_that("summary runs with ~ f + x and type = 'model_probs'", {
  expect_no_error(summary(bma1, type = 'model_probs'))
})

test_that("summary runs with ~ f + x and type = 'model_odds'", {
  expect_no_error(summary(bma1, type = 'model_odds'))
})

test_that("summary runs with ~ f + x and type = 'model_bfs'", {
  expect_no_error(summary(bma1, type = 'model_bfs'))
})

test_that("summary runs with ~ f + x and type = 'est'", {
  expect_no_error(summary(bma1, type = 'est'))
})

# estimates with ~ x (only numeric predictor)
lm2 = lm(body_mass ~ flipper_len,
         data = na.omit(penguins))
bma2 = bma(lm2)

test_that("summary runs with ~ x and type = 'est'", {
  expect_no_error(summary(bma2, type = 'est'))
})

# estimates with ~ f (only factor)
lm3 = lm(body_mass ~ island,
         data = na.omit(penguins))
bma3 = bma(lm3)

test_that("show_emmeans runs", {
  expect_no_error(show_emmeans(bma3, factors = "island"))
})

test_that("summary runs with ~ f and type = 'est'", {
  expect_no_error(summary(bma3, type = 'est'))
})
