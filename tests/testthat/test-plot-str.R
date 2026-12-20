library(methods)

test_that("test nested levels", {
  skip_on_cran()
  iris_output <- plot_str(iris, print_network = FALSE)
  expect_equal(length(iris_output), 2)
  obj <- list(list(list(list("a" = 1L))))
  obj_output <- plot_str(obj, print_network = FALSE)
  expect_equal(obj_output$children[[1]]$children[[1]]$children[[1]]$children[[1]]$name, "a (int)")
})

test_that("test returned object is valid json", {
  skip_on_cran()
  skip_if_not_installed("jsonlite")
  set.seed(1)
  obj <- list(lm(rnorm(5) ~ letters[1:5]), list(iris), list(list(list("a" = 1L))))
  obj_output <- plot_str(obj, print_network = FALSE)
  expect_true(jsonlite::validate(jsonlite::toJSON(obj_output)))
})

test_that("test S4 objects", {
  setClass("DataExplorerPlotStrTest", representation("a" = "character", "b" = "numeric", "c" = "logical"))
  test1 <- new("DataExplorerPlotStrTest", "a" = "test", "b" = 123, "c" = TRUE)
  test2 <- new("DataExplorerPlotStrTest", "b" = 456, "c" = FALSE)
  str_output <- plot_str(list(test1, test2), print_network = FALSE)
  expect_equal(str_output$children[[1]]$children[[1]]$name, "@a (chr)")
  ## The second object's slots repeat the first's: made unique, no longer mangled by make.names ("X.c", #230)
  expect_equal(str_output$children[[2]]$children[[3]]$name, "@c.1 (logi)")
})

test_that("test object with 1000 columns", {
	df1 <- data.frame(replicate(1000L, sample.int(10)))
	str_df1 <- plot_str(df1, print_network = FALSE)
	expect_equal(length(str_df1), 2L)
	expect_equal(length(str_df1[[2]]), 1000L)
})

test_that("names containing a colon are kept (#230)", {
  df <- data.frame(`a:b` = 1:3, c = letters[1:3], check.names = FALSE)
  out <- plot_str(df, print_network = FALSE)
  expect_equal(vapply(out$children, `[[`, "", "name"), c("a:b (int)", "c (chr)"))
  nested <- plot_str(list(`x:y` = list(`p:q` = 1L, r = "s")), print_network = FALSE)
  expect_equal(nested$children[[1]]$name, "x:y (List of 2)")
  expect_equal(vapply(nested$children[[1]]$children, `[[`, "", "name"), c("p:q (int)", "r (chr)"))
})

test_that("names with spaces, dollar signs and colons are kept (#230)", {
  df <- data.frame(`a b` = 1:3, `a$b` = 1:3, `a:b` = 1:3, c = letters[1:3], check.names = FALSE)
  out <- plot_str(df, print_network = FALSE)
  expect_equal(vapply(out$children, `[[`, "", "name"), c("a b (int)", "a$b (int)", "a:b (int)", "c (chr)"))
  nested <- plot_str(list(`x y` = list(`p$q` = 1L, `r s:t` = "s")), print_network = FALSE)
  expect_equal(nested$children[[1]]$name, "x y (List of 2)")
  expect_equal(vapply(nested$children[[1]]$children, `[[`, "", "name"), c("p$q (int)", "r s:t (chr)"))
})

test_that("repeated names are made unique without mangling them (#230)", {
  out <- plot_str(list(`a b` = 1, `a b` = 2, `a:b` = list(`a b` = 3)), print_network = FALSE)
  expect_equal(vapply(out$children, `[[`, "", "name"), c("a b (num)", "a b.1 (num)", "a:b (List of 1)"))
  expect_equal(out$children[[3]]$children[[1]]$name, "a b.2 (num)")
})

test_that("colons and dollar signs in values do not cut the type short (#230)", {
  df <- data.frame(check.names = FALSE, "x:y" = factor(c("p:q", "r")), z = factor("a$b"))
  out <- plot_str(df, print_network = FALSE)
  expect_equal(vapply(out$children, `[[`, "", "name"),
               c("x:y (Factor w/ 2 levels \"p:q\",\"r\")", "z (Factor w/ 1 level \"a$b\")"))
  ## str's own separators still end the type, as before
  expect_equal(plot_str(iris, print_network = FALSE)$children[[5]]$name,
               "Species (Factor w/ 3 levels \"setosa\",\"versicolor\",)")
  expect_equal(plot_str(list(d = iris), print_network = FALSE)$children[[1]]$name, "d ('data.frame')")
})
