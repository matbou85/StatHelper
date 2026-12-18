#' Correlation test decision helper
#'
#' @description `Cor` is a statistical package to help the user making the right 
#' decision on which correlation test to perform on the data provided as input.
#' Please note that a Pearson test assumes a linear relationship between x and y, 
#' so the scatterplot returned when quiet = FALSE should always be checked.
#'
#' @param x As input data. The input should be numeric.
#' @param y As input data. The input should be numeric.
#' @param quiet If the user wants to add the suggested test as a result. Default = TRUE
#'
#' @return A suggestion message on which statistical test to perform, some tests 
#' and a ggplot object for some tests (if quiet = FALSE).
#'
#' @examples
#' # The following example is based on the iris dataset:
#'
#' ## Example 1
#' Cor(x = iris$Sepal.Length, y = iris$Sepal.Width)
#'
#' ## Example 2
#' Cor(x = mtcars$mpg, y = mtcars$drat, quiet = FALSE)
#'
#' @import ggplot2
#'
#' @export


Cor <- function(x,
                y,
                quiet = TRUE){
  
  # Check user input --------------------------------------------------------
  if(inherits(x, "data.frame")){
    stop("'x' should be a vector")
  }
  if(!is.numeric(x)){
    stop("'x' should be a numeric vector")
  }
  if(!is.numeric(y)){
    stop("'y' should be a numeric vector")
  }
  if(length(x) != length(y)){
    stop("'x' and 'y' should have the same length")
  }
  
  ## correlation tests
  norm1 <- stats::shapiro.test(x)
  norm2 <- stats::shapiro.test(y)
  out1 <- grDevices::boxplot.stats(x)$out
  out2 <- grDevices::boxplot.stats(y)$out
  note <- paste0(" Please also check the scatterplot: the relationship should be linear ",
  "for a Pearson test and monotonic for a Spearman or Kendall test.")
  
  if((norm1$p.value > 0.05) && (norm2$p.value > 0.05) && length(out1) == 0 && length(out2) == 0){
    msg <- paste0("Suggest: According to the data the user provided a ", 
                  crayon::red$bold$underline("Pearson test"), 
                  " is suggested because the data are not significantly different ",
                  "from normal (Shapiro-Wilk normality test > 0.05) ",
                  "and no outliers were detected.", note)
    cat(msg, "\n")
    
    test <- stats::cor.test(x, y, method = "pearson")
    plot <- ggplot(mapping = aes(x=x, y=y)) +
      geom_point(shape=18, color="black", size = 3)+
      theme_classic() +
      geom_smooth(method=stats::lm,  linetype="dashed",
                  color="darkred", fill="blue") +
      annotate("text", x=Inf, y=Inf,
               label= paste0("r = ", format(round(test[["estimate"]], digits=2), 
                                            nsmall = 1),
                             ", p = ", 
                             signif(test[["p.value"]], 
                                    digits=3)),
               vjust=1, hjust=1, size = 6)
    if(quiet){
      return(invisible(list(msg)))
    }else {
      return(list(msg, norm1, norm2, test, plot))
    }
  }else if(length(out1) != 0 | length(out2) != 0){
    msg <- paste0("Suggest: According to the data the user provided a ",
                  crayon::red$bold$underline("Kendall test"), 
                  " is suggested because outliers were detected ",
                  "(Kendall's tau is less affected by outliers).", note)
    cat(msg, "\n")
    
    test <- stats::cor.test(x, y, method = "kendall")
    plot <- ggplot(mapping = aes(x=x, y=y)) +
      geom_point(shape=18, color="black", size = 3)+
      theme_classic() +
      geom_smooth(method="loess",  linetype="dashed",
                  color="darkred", fill="blue") +
      annotate("text", x=Inf, y=Inf,
               label= paste0("tau = ", format(round(test[["estimate"]], digits=2), 
                                              nsmall = 1),
                             ", p = ", signif(test[["p.value"]], digits=3)),
               vjust=1, hjust=1, size = 6)
    if(quiet){
      return(invisible(list(msg)))
    }else {
      return(list(msg, norm1, norm2, test, plot))
    }
  }else {
    msg <- paste0("Suggest: According to the data the user provided a ",
                  crayon::red$bold$underline("Spearman test"), 
                  " is suggested because the data are significantly different ",
                  "from normal (Shapiro-Wilk normality test <= 0.05) ",
                  "and no outliers were detected.", note)
    cat(msg, "\n")
    
    test <- stats::cor.test(x, y, method = "spearman", exact = FALSE)
    plot <- ggplot(mapping = aes(x=x, y=y)) +
      geom_point(shape=18, color="black", size = 3)+
      theme_classic() +
      geom_smooth(method="loess",  linetype="dashed",
                  color="darkred", fill="blue") +
      annotate("text", x=Inf, y=Inf,
               label= paste0("rho = ", format(round(test[["estimate"]], 
                                                    digits=2), 
                                              nsmall = 1),
                             ", p = ", signif(test[["p.value"]], digits=3)),
               vjust=1, hjust=1, size = 6)
    if(quiet){
      return(invisible(list(msg)))
    }else {
      return(list(msg, norm1, norm2, test, plot))
    }
  }
}
