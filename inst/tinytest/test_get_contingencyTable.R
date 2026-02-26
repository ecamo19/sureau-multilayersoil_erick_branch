#This is a test to check if the output types defined  are in the proper format
tst_current <- get_contingencyTable(varnames = "PPT", preset = "simple", resolution = "subdaily")
rownames(tst_current) <- NULL
tst_target <- data.frame(variable = "PPT", name = "PPT", aggregation = as.character(NA), resolution = "subdaily", digits = as.integer(2))
expect_identical(tst_current, tst_target)
