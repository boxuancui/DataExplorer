## Safety net: every exported function with its formals.
test_that("the exported API is unchanged", {
  ns <- asNamespace("DataExplorer")
  fs <- sort(getNamespaceExports("DataExplorer"))
  expect_snapshot(for (f in fs) cat(f, " ", paste(trimws(deparse(args(get(f, ns)))), collapse = " "), "\n", sep = ""))
})
