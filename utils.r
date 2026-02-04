
get_DIRS <- function()  {
    args <- commandArgs(trailingOnly = TRUE)
    if (length(args) == 0) {
        dirs <- list.dirs(".", full.names = FALSE, recursive = FALSE)
        dirs <- dirs[grepl("^4ree", dirs)]
    } else {
        dirs <- args
    }
    return(dirs)
}

get_cut_dt <- function(dir) {
    fn <- file.path(dir, "out", "policy", "cuts.parquet")
    dt <- as.data.table(read_parquet(fn))
    dt[, case := dir]
    return(dt)
}

prepare_dt_plot <- function(dt) {
    dt <- dt[state_variable_name != "INTERCEPT"]
    dt[, label := paste0(state_variable_name, "=", state_variable_id)]
    dt
}
