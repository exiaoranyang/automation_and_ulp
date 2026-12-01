### find mode of given column ----

get_mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(na.omit(x),ux)))]
}

### formula build helper ----

make_fml <- function(y, x, controls, fe = NULL) {
  rhs <- paste(c(x, controls), collapse = " + ")
  if (!is.null(fe)) rhs <- paste(rhs, "|", fe)
  as.formula(paste(y, "~", rhs))
}