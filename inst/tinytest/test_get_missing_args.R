# Unit tests for function get_missing_args
# Function testfun returns the sum of a and b if all arguments are properly set
# The returned value is only for the purpose of setting an expected return value 
testfun <- function(a, b = 1, ...) {
  if (length(get_missing_args())) {
    stop("missing arguments without defaults: ",
         paste(get_missing_args(), collapse = ", "))
  }
  a + b
}

# all args set, expected sum of a+b = 1+1 = 2
expect_equal(testfun(a = 1, b = 1), 2)

# all args set (b from default), expected sum of a+b = 1+1 = 2
expect_equal(testfun(a = 1), 2)

# all args set, though z is not necessary, expected sum of a+b = 1+1 = 2
expect_equal(testfun(a = 1, b = 1, z), 2)

# expect error since arg a is missing with no default
expect_error(testfun())
