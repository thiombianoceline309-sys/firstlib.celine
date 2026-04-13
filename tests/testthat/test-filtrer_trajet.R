test_that("multiplication works", {
  expect_equal(2 * 2, 4)
})

test_that("filtrer_trajet() filtre correctement les boucles", {
  df <- data.frame(
    `Numéro de boucle` = c(1, 2, 3, 2),
    x = c(10, 20, 30, 40),
    check.names = FALSE
  )

  res <- filtrer_trajet(df, boucles = c(2, 3))

  expect_equal(nrow(res), 3)
  expect_true(all(res$`Numéro de boucle` %in% c(2, 3)))
})

