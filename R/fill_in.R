#' Fill in missing values of a variable from one data frame with the values from another variable.
#'
#' \code{fill_in} uses values of a variable from one data set to fill in missing values in another.
#' 
#' @param x the data frame with the variable you would like to fill in.
#' @param y the data frame with the variable you would like to use to fill in \code{x}.
#' @param target a character string of the name of the variable in \code{x} you want to fill in.
#' @param src an optional character string of variable name in \code{y} that you would like to use to fill in.
#' @param by a character vector of variable names that are shared by \code{x} and \code{y} that can be used to join the data frames.
#' 
#' @examples 
#' # Create data set with missing values
#' naDF <- data.frame(a = sample(c(1,2), 100, rep=TRUE), 
#'                    b = sample(c(3,4), 100, rep=TRUE), 
#'                    fNA = sample(c(100, 200, 300, 400, NA), 100, rep=TRUE))
#'
#' # Created full data set
#' fillDF <- data.frame(a = c(1,2,1,2), 
#'                      b = c(3,3,4,4),
#'                      fFull = c(100, 200, 300, 400))
#'
#' # Fill in missing f's from naDF with values from fillDF
#' FilledInData <- fill_in(naDF, fillDF, target = "fNA", src = "fFull", by = c("a", "b"))
#'
fill_in <- function(x, y, target, src = NULL, by = intersect(colnames(x), colnames(y))) {
  # Give src the same name as var1 if src is NULL
  if (is.null(src)){
    src <- target
  } else {
    src <- src
  }
  
  # Give var a generic name
  names(x)[match(target, names(x))] <- "VarGen"
  names(y)[match(src, names(y))] <- "VarGen.1"
  
  # Convert data frames to data.table type objects
  xTemp <- data.table::data.table(x, key = by)
  yTemp <- data.table::data.table(y, key = by)
  
  # Merge data.tables
  OutDT <- yTemp[xTemp]
  
  # Tell the user how many values will be filled in
  SubNA <- OutDT[, list(VarGen, VarGen.1)]
  SubNA <- subset(SubNA, is.na(VarGen) & !is.na(VarGen.1))
  print(paste(nrow(SubNA), "NAs were replaced."))
  
  # Fill in missing values from x with values from y
  OutDT <- OutDT[is.na(VarGen), VarGen := VarGen.1]
  
  # Convert back to data frame
  OutDF <- data.frame(OutDT)
  
  # Tell the user what the correlation coefficient is between the variables
  SubNoNA <- subset(OutDF, !is.na(VarGen) & !is.na(VarGen.1))
  HowMany <- nrow(SubNoNA)
  CORR <- cor(SubNoNA$VarGen, SubNoNA$VarGen.1, use = "complete.obs")
  print(paste("The correlation between", target, "and", src, "is", round(CORR, digits = 3), "based on", HowMany, "shared observations." ))
  
  # Remove uncombined variable and return main variable's name
  names(OutDF)[match("VarGen", names(OutDF))] <- target
  Keepers <- setdiff(names(OutDF), "VarGen.1")
  OutDF <- OutDF[, Keepers]
  OutDF
}

