# newWB
#' @title newWB
#' @description Description ...
#' @return a new WB object
#' @examples
#' # TODO:
newWB <- function() {
  list()
}

# addWB
#' @title addWB
#' @description Description ...
#' @param WB a WB object
#' @return an extended WB object
#' @examples
#' # TODO:
addWB <- function(WB) {
  WB[[length(WB) + 1]] <- list()
  return(WB)
}

# updateWB
#' @title updateWB
#' @description Description ...
#' @inheritParams addWB
#' @param upd a list of variables to be updated to WB
#' @param append logical. Append to current element in WB (TRUE, the default) or to a new one (FALSE)?
#' @return an extended WB object
#' @examples
#' # TODO:
updateWB <- function(WB, upd, append = TRUE) {
  # add a new element before updating if append==TRUE
  if (append) WB <- addWB(WB = WB)
  WB[[length(WB)]][names(upd)] <- upd
  return(WB)
}


# # comparison of list aggregation approaches -------------------------------
# # 
# # - fun1 is the faster quasi-type-conserving (attributes are re-assigned)
# # - fun2 is the slower fully type-conserving
# # - fun1 is a lot faster than fun2 with increasing differences the bigger
# #   the list gets
# # - in the comparison differences are about times 5~20 for most value types
# #   and increasing with vector lengths. especially datetime objects seem to be
# #   performing very bad for fun2
# # - testing with the actual model differences are more about times 3~5
# # - type-conserving aggregation is desirable due to more robustness
# # - though, re-assigning attributes: is there a realistic use case where it
# #   would fail?
# 
# # quasi-type-conserving
# foo <- lapply(1:1e2, function(x) Sys.time() + 60*c(1:10))
# fun1 <- function(lst) {
#   # assuming all elements in the lists have the same attributes
#   atts <- attributes(lst[[1]][1])
#   tmp <- apply(X = do.call(what = "cbind", args = lst),
#                MARGIN = 1, FUN = "first", na.rm = TRUE)
#   attributes(tmp) <- atts
#   return(tmp)
# }
# # type-conserving
# fun2 <- function(lst) {
#   tmp <- do.call(what = "rbind", args = lapply(X = lst, FUN = "as.list"))
#   tmp <- lapply(X = 1:ncol(tmp), FUN = function(y) do.call("c", tmp[,y]))
#   tmp <- mapply(FUN = "first", tmp,
#                 MoreArgs = list(na.rm = TRUE), SIMPLIFY = FALSE)
#   return(do.call("c", tmp))
# }
# microbenchmark::microbenchmark("quasi-type-conserving" = fun1(foo),
#                                "type-conserving" = fun2(foo),
#                                check = "equal")
# 
# 
# aggregateWB
#' @title aggregateWB
#' @description Description ...
#' @inheritParams addWB
#' @param contingencyTable a respective contingency table
#' @return an aggregated WB object
#' @examples
#' # TODO:
aggregateWB <- function(WB, contingencyTable) {
  ret <- lapply(X = seq_len(nrow(contingencyTable)), FUN = function(x) {
    # select variable
    tmp <- lapply(X = WB, FUN = function(y) y[[contingencyTable$name[x]]])
    # check length of the first variable (all others have the same length)
    len <- length(tmp[[1]])
    
    if (len == 1) {
      # simple aggregation across all time steps
      tmp <- do.call(what = contingencyTable$aggregation[x],
                     args = list(do.call(what = "c", tmp), na.rm = TRUE))
      if (!length(tmp)) tmp <- NA
      return(tmp)
      
    } else if (len > 1) {
      # variable is a vector, aggregate each element across all time steps
      
      #__ faster non-type-conserving method, e.g. transforms POSIXct to numeric
      #   - technically this could be done, since datetime objects should be
      #     of length 1
      #   - the slower method is safer though and "only" 3~5 times slower, which
      #     is still negligible comparing overall simulation times
      #   - re-assigning the type back to the vector might be tedious, e.g.
      #     POSIXct can be re-created with origin="1970-01-01", but POSIXt or
      #     other formats would need to be hard-coded as well?
      # return(apply(X = do.call(what = "cbind", args = tmp),
      #              MARGIN = 1, FUN = contingencyTable$aggregation[x], na.rm = TRUE))
      
      #__ slower but type-conserving method
      # set up matrix-like structure in list for subsetting
      tmp <- do.call(what = "rbind", args = lapply(X = tmp, FUN = "as.list"))
      # vectorise elements, i.e. column
      tmp <- lapply(X = seq_len(ncol(tmp)), FUN = function(y) do.call("c", tmp[,y]))
      # apply aggregation function to each vector
      tmp <- mapply(FUN = contingencyTable$aggregation[x], tmp,
                    MoreArgs = list(na.rm = TRUE), SIMPLIFY = FALSE)
      
      # re-establish original vector structure with aggregated values
      tmp <- do.call("c", tmp)
      if (!length(tmp)) tmp <- rep(NA, len)
      return(tmp)
      
    } else {
      # variable is empty
      # TODO: return error instead of NA?
      return(NA)
    }
  })
  names(ret) <- contingencyTable$variable
  return(list(ret))
}


# # TODO: could be useful for input/output and state-handling
# convertDF2WB <- function(DF) {}


# this is not a nice solution, but it preserves time formats at least and fully
# flattens the variable vectors to a single row with uniquely named columns
# 
# convertWB2DF
#' @title convertWB2DF
#' @description Description ...
#' @inheritParams addWB
#' @param vars a character vector of variable names
#' @return an aggregated WB object
#' @examples
#' # TODO:
convertWB2DF <- function(WB, vars = NULL) {
  # check output variables
  if (is.null(vars)) {
    vars <- Reduce(f = "intersect", x = lapply(X = WB, FUN = "names"))
  } else {
    WBvars <- Reduce(f = "intersect", x = lapply(X = WB, FUN = "names"))
    if (!all(vars %in% WBvars)) {
      stop(paste("Invalid specified output variables:",
                 paste(vars[!(vars %in% WBvars)], collapse = ", ")))
    }
  }
  
  # subset WB to vars
  WB <- lapply(X = WB, FUN = function(x) x[vars])
  
  # flatten vectors in list to single elements with numbered name distinction
  ret <- lapply(X = seq_along(WB), FUN = function(x) {
    do.call(what = "c", args = lapply(X = seq_along(WB[[x]]), FUN = function(y) {
      # get variable y of time step x as named list
      tmp <- WB[[x]][y]
      
      # create numbered list element names for each vector element if length > 1
      if (length(tmp[[1]]) > 1) {
        nam <- names(tmp)
        tmp <- as.list(tmp[[1]])
        names(tmp) <- paste(nam, seq_along(tmp), sep = "_")
      }
      
      return(tmp)
    }))
  })
  
  #__ expensive data frame creation to keep object types unchanged (i.e. POSIXct)
  
  # set up matrix-like structure in list for subsetting
  ret <- do.call(what = "rbind", args = ret)
  
  # create vectors of all time steps per variable
  cols <- colnames(ret)
  names(cols) <- cols
  ret <- lapply(X = cols, FUN = function(x) do.call(what = "c", args = ret[,x]))
  
  # create data frame from list of vectors per variable
  ret <- do.call(what = "data.frame", args = ret)
  
  return(ret)
}

# # testing new writer
# tWB <- list(list(a=Sys.time(),b=rep(3, 3),c=4), list(a=Sys.time(), b=rep(4, 3), c="5"))
# tmp <- tempfile()
# wWB <- writeWB(tmp)
# wWB(WB = tWB)
# cat(readLines(con = tmp), sep = "\n")
# 
# writeWB
#' @title writeWB
#' @description Description ...
#' @param fpath a character vector of variable names
#' @param overwrite logical. Overwrite existing files (TRUE, the default) or not (FALSE)?
#' @return a writing function (closure) is returned
#' @examples
#' # TODO:
writeWB <- function(fpath, overwrite = TRUE) {
  # this is a closure that needs to be initialized to an R object. it works like
  # a function afterwards that writes a WB object to the specified location
  # 
  # colnames are only written upon the first writing call
  # if overwrite==FALSE and the file already exists upon initiating this
  # function, then data will be appended without writing the colnames
  .init <- TRUE
  .cnames <- TRUE
  .append <- FALSE
  if (file.exists(fpath)) {
    if (overwrite) {
      file.remove(fpath)
    } else {
      # do not write new colnames and append rows to existing file
      .cnames <- FALSE
      .append <- TRUE
    }
  }
  function(x) {
    utils::write.table(x = x, file = fpath, append = .append, quote = FALSE,
                       sep = ";", row.names = FALSE, col.names = .cnames)
    # ensure initialisation is done only once
    if (.init) {
      .init <<- FALSE
      .append <<- TRUE
      .cnames <<- FALSE
    }
  }
}

# readWB
#' @title readWB
#' @description Description ...
#' @param fpath a character vector of variable names
#' @param timecol a named vector specifying the formatting of the time stamp.
#' The name attribute specifies the column that contains the time stamp.
#' @return a data frame
#' @examples
#' # TODO:
readWB <- function(fpath, timecol = c(datetime = "%Y-%m-%d %H:%M")) {
  # load output file
  WB <- utils::read.csv(file = fpath, header = T, dec = ".", sep = ";")
  # datetime handling
  if (names(timecol) %in% colnames(WB)) {
    dt <- names(timecol)
    WB[[dt]] <- as.POSIXct(x = WB[[dt]], format = timecol)
  }
  return(WB)
}
