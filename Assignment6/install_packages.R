# AI-assisted setup script. Run only if dependencies are not installed.
required <- c("shiny","ggplot2","quantmod")
missing <- required[!vapply(required,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos="https://cloud.r-project.org")
stopifnot(all(vapply(required,requireNamespace,logical(1),quietly=TRUE)))
cat("Dependencies available:",paste(required,collapse=", "),"\n")
