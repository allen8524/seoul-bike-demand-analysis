packages <- c("dplyr", "ggplot2", "class")
missing <- packages[!(packages %in% installed.packages()[, "Package"])]
if (length(missing) > 0) {
  install.packages(missing)
}
