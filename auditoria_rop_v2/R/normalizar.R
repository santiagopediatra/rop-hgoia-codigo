normalizar_normal <- function(df) {
  df[] <- lapply(df, function(x) {
    if (is.factor(x)) x <- as.character(x)
    if (is.character(x)) sub("^\\s*(NORMA|NORML)\\s*$", "NORMAL", x) else x
  })
  df
}
