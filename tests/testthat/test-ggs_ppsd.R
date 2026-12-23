if (!exists("ggs_ppsd", mode = "function")) {
  suppressPackageStartupMessages({
    library(dplyr)
    library(tidyr)
    library(ggplot2)
  })
  pkg_root <- if (file.exists("R/ggs_ppsd.R")) "." else file.path("..", "..")
  source(file.path(pkg_root, "R", "functions.R"), local = TRUE)
  source(file.path(pkg_root, "R", "ggs.R"), local = TRUE)
  source(file.path(pkg_root, "R", "ggs_ppsd.R"), local = TRUE)
  load(file.path(pkg_root, "data", "linear.rda"), envir = environment())
} else {
  utils::data("linear", package = "ggmcmc", envir = environment())
}

get_plot_labs <- function(p) {
  if (exists("get_labs", envir = asNamespace("ggplot2"))) {
    ggplot2::get_labs(p)
  } else {
    p$labels
  }
}

test_that("ggs_ppsd sets the x-axis label to posterior predictive standard deviation", {
  p <- ggs_ppsd(ggs(s.y.rep), outcome = y)
  labs <- get_plot_labs(p)
  expect_identical(labs$x, "Posterior predictive standard deviation")
  expect_identical(labs$y, "count")
})
