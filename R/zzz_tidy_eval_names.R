# Column names referenced by ggplot2 and dplyr in non-standard evaluation.
# Declaring these as data columns avoids false global-variable notes in R CMD check.
utils::globalVariables(c(
  "Freq", "Jump_Length", "Mean", "Model", "N", "P", "Probability",
  "Roll", "Value", "Var1", "density", "goal", "l", "m", "se",
  "team", "u", "x", "y", "y1", "y2"
))
