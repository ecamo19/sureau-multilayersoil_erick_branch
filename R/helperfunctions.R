# get_missing_args
#' @title Check if arguments are specified
#' @description
#' Checks if all objects in a given environment (see details) are specified.
#' This can be used to e. g. check if all the function arguments of the calling function are specified, which is the default behaviour of this function.
#' @inheritParams base::parent.frame
#' @inheritParams base::objects
#' @return A character vector containing names of missing objects
#' @export
#' @details
#' For further details on setting the environment with argument `n` see [base::parent.frame()].
#' 
#' For further details on the argument `all.names` see [base::objects()].
#' @examples
#' testfun <- function(a, b = 1, ...) {
#'   if (length(get_missing_args())) {
#'     stop("missing arguments without defaults: ",
#'          paste(get_missing_args(), collapse = ", "))
#'   }
#'   a + b
#' }
#' # successful example
#' testfun(a = 1, b = 1)
#' # unsuccessful example returning error
#' # testfun()
#' # note: unevaluated ellipsis arguments are not checked (e. g. z is undefined)
#' testfun(a = 1, b = 1, z)
get_missing_args <- function(n = 1, all.names = FALSE) {
  # get reference environment
  envParentFrame <- parent.frame(n = n)
  # get arguments of reference environment
  fun_args <- objects(envir = envParentFrame, all.names = all.names)
  
  # if no arguments exist return empty vector
  if (!length(fun_args)) return(fun_args)
  
  # check if arguments are set by trying to obtain them
  # returns logical vector in respect to arguments
  missing_args <- do.call(c, lapply(fun_args, function(x) {
    tryCatch(expr = {
      get(x, envir = envParentFrame)
      return(FALSE)
    }, error = function(e) {
      return(TRUE)
    })
  }))
  
  # return missing arguments
  return(fun_args[missing_args])
}

# first
#' @title Get first element of an object
#' @description Used as an additional option for aggregation options
#' @inheritParams utils::head
#' @param na.rm logical. Should missing values (including NaN) be removed?
#' @return The first element of `x`
#' @export
first <- function(x, na.rm = FALSE, ...) {
  if (na.rm) x <- stats::na.omit(x)
  utils::head(x = x, n = 1, ...)
}

# last
#' @title Get last element of an object
#' @description Used as an additional option for aggregation options
#' @inheritParams first
#' @return The last element of `x`
#' @export
last <- function(x, na.rm = FALSE, ...) {
  if (na.rm) x <- stats::na.omit(x)
  utils::tail(x = x, n = 1, ...)
}

# round_commercial
#' @title Commercial rounding
#' @description Commercial ("conventional") rounding, i.e. half away from zero, unlike \link[base:Round]{round}, which rounds to even digits.
#' @inheritParams base::round
#' @return Returns numeric(s) rounded half away from zero to the nearest n-th digit.
#' @seealso \link[base:Round]{round}
#' @export
#' @examples
#' # Compare the differences between "round to even digit" and "round half away from zero"
#' vec <- c( -1.5, -0.5, 0.5, 1.5)
#' round(x = vec, digits = 0)
#' round_commercial(x = vec, digits = 0)
round_commercial <- function(x, digits = 0, ...) {
  # adding 0.1 should be 0.5, but leads to "round to even digit" equivalent base R rounding
  round(sign(x) * (abs(x) * 10^digits + 0.1) / 10^digits, digits = digits, ...)
}

# timeIncrementer
#' @title Assess computational times
#' @description Assess computational times of parts of the code
#' @return An incrementer object (closure) is returned
#' @export
#' @examples
#' # # NOT RUN
#' # timelog <- timeIncrementer()
#' # # start logging of section one
#' # timelog$start("section one")
#' # # run some code
#' # Sys.sleep(0.1)
#' # # start section two
#' # timelog$start("section two")
#' # # run some more code
#' # Sys.sleep(0.5)
#' # # end section two
#' # timelog$end("section two")
#' # Sys.sleep(0.1)
#' # # end section one
#' # timelog$end("section one")
#' # # show results of all logged times
#' # timelog$showAll()
#' # # print a summary to console (precentages relate to the total time the logger
#' # # was active )
#' # timelog$summary()
timeIncrementer <- function() {
  .total <- double()
  .start <- list()
  .times <- list()
  start <- function(x) {
    # if (!length(.start)) .total <<- sum(.total, as.double(Sys.time()), na.rm = TRUE)
    if (!length(.start)) .total <<- sum(as.double(Sys.time()), -.total, na.rm = TRUE)
    if (is.null(.times[[x]])) .times[[x]] <<- double(1)
    .start[[x]] <<- as.double(Sys.time())
  }
  end <- function(x) {
    if (is.null(.start[[x]])) stop(paste(x, "has not been started yet"))
    .times[[x]] <<- .times[[x]] + as.double(Sys.time()) - .start[[x]]
    .start[[x]] <<- NULL
    if (!length(.start)) .total <<- as.double(Sys.time()) - .total
  }
  endAll <- function() {
    invisible(lapply(X = names(.start), FUN = function(x) end(x)))
  }
  show <- function(x) {
    .times[[x]]
  }
  showAll <- function() {
    do.call(what = "c", args = .times)
  }
  showTotal <- function() {
    c("Total" = .total)
  }
  summary <- function() {
    vals <- showAll()
    tot <- showTotal()
    nms <- paste0(c(names(vals), names(tot)), ":")
    nms <- sprintf(fmt = paste0("%-", max(nchar(nms)), "s"), nms)
    perc <- paste0(sprintf(fmt = "%6.2f", c(100 * vals / tot, 100)), "%")
    secs <- paste(c(vals, tot), "secs")
    cat("\n")
    cat(paste(paste(nms, perc, secs, sep = " "), collapse = "\n"))
    cat("\n")
  }
  getHidden <- function() {
    list(total = .total, start = .start, times = .times)
  }
  # return(list(start = start, end = end, endAll = endAll,
  #             show = show, showAll = showAll, showTotal = showTotal,
  #             summary = summary, getHidden = getHidden))
  # 
  # return all defined functions
  .env <- environment()
  ret <- ls(envir = .env)
  names(ret) <- ret
  ret <- lapply(X = ret, FUN = function(x) get(x = x, envir = .env))
  ret <- ret[do.call(what = "c", args = lapply(X = ret, FUN = "is.function"))]
  return(ret)
}


# progress
#' @title progress
#' @description Custom progress bar
#' @param end the number of increments at which 100% of progress is reached
#' @param width max number of characters provided for text output
#' @return a closure function to increment the progress bar
#' @export
#' @examples
#' # # NOT RUN
#' # years <- 1990:1991
#' # days <- as.numeric(strftime(as.POSIXct(x = paste0(years, "-12-31"), format = "%Y-%m-%d"), format = "%j"))
#' # pb <- progress(end = sum(days))
#' # for(ii in 1:length(years)) {
#' # for (doy in 1:days[ii]) {
#' #     pb(msg = paste("Running year", years[ii], "day", doy))
#' #     Sys.sleep(0.005)
#' #   }
#' # }
progress <- function(end, width = getOption("width"), update_interval = 0) {
  # force-evaluate the specified arguments with the function call to prevent
  # tricky errors with R's lazy evaluation
  for (arg in objects(all.names = TRUE)) {
    eval(expr = parse(text = arg), envir = NULL)
  }
  .step <- 0
  .msg <- ""
  .upd <- as.numeric(Sys.time())
  
  # set last message (and shorten if needed)
  set_msg <- function(msg = NULL) {
    if (!is.null(msg)) {
      # -7 because "[100%] " is 7 characters
      if (nchar(msg) > width - 7) {
        msg <- sprintf(fmt = "%s...", substr(x = msg, start = 1, stop = width - 10))
      }
      .msg <<- msg
    }
  }
  
  # output progress to console
  output_progress <- function() {
    cat(sprintf(fmt = sprintf(fmt = "\r%%-%ds", width), # ensure length equals width
                sprintf(fmt = "[%3d%%] %s", round(100 * .step / end), .msg)))
    utils::flush.console()
  }
  
  # the function returned is differentiated on whether update_interval is
  # specified or not to prevent unnecessary checking of arguments
  # `force` and `update_interval`
  if (update_interval) {
    # Only update if the time elapsed is greater than the update interval
    function(x = 1, msg = NULL, force = FALSE) {
      .step <<- .step + x
      set_msg(msg)
      upd <- as.numeric(Sys.time())
      if (force || upd - .upd > update_interval) {
        .upd <<- upd
        output_progress()
      } 
    }
  } else {
    # ... in case argument force is used (will not be used here)
    function(x = 1, msg = NULL, ...) {
      .step <<- .step + x
      set_msg(msg)
      output_progress()
    }
  }
}
