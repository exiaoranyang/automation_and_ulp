### find mode of given column ----

get_mode <- function(x) {
  ux <- unique(x)
  ux[which.max(tabulate(match(na.omit(x),ux)))]
}

