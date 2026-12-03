### find mode of given column ----

get_mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(na.omit(x),ux)))]
}

### formula build helper ----

make_fml <- function(y, x, controls = NULL, fe = NULL) {
  rhs_terms <- c(x, controls)
  rhs <- paste(rhs_terms, collapse = " + ")
  if (!is.null(fe) && length(fe) > 0) {
    rhs <- paste(rhs, "|", paste(fe, collapse = " + "))
  }
  as.formula(paste(y, "~", rhs))
}