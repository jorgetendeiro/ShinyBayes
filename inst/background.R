# Run by start_background() in a separate R process.
# Arguments: port, what to serve, and the library paths of the calling session.
args <- commandArgs(trailingOnly = TRUE)
.libPaths(strsplit(args[3], .Platform$path.sep, fixed = TRUE)[[1]])
ShinyBayes:::serve(args[2], as.integer(args[1]))
