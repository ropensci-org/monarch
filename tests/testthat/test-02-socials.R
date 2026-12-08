test_that("gh_search()", {
  skip_if_offline()

  # Assume first if only one option
  rlang::with_interactive(
    value = FALSE,
    expect_message(
      g <- gh_search(name = "Steffi E. LaZerte", pkg = "weathercan"),
      "Finding GitHub"
    )
  )
  expect_equal(g, "steffilazerte")

  # Don't assume if multiple
  rlang::with_interactive(
    value = FALSE,
    expect_message(
      g <- gh_search(name = "Bart Vanhoorne", pkg = "worrms"),
      "Finding GitHub"
    )
  )
  expect_equal(g, NA)
})
