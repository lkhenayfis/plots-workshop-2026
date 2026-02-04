library(arrow)
library(data.table)
library(ggplot2)

source("utils.r")

parse_stats_plot <- function(dt, n_smooth = 20) {

    dt_wide <- dcast(dt, stage + cut_index ~ label, value.var = "coefficient")
    dt_wide[, summed_coef := rowSums(.SD), .SDcols = patterns("STORAGE")]
    dt_wide <- split(dt_wide, by = "stage")
    dt_wide <- lapply(dt_wide, function(x) setorder(x, summed_coef))

    dt_wide <- lapply(dt_wide, function(x) {
        x[, summed_coef_index := seq_len(.N)]
        return(x)
    })

    dt_wide <- rbindlist(dt_wide)

    dt_long <- melt(
        dt_wide[, .SD, .SDcols = -c("summed_coef")],
        id.vars = c("stage", "cut_index", "summed_coef_index"),
        variable.name = "label",
        value.name = "coefficient"
    )

    dt_long[, coefficient_smooth := frollmean(coefficient, n = n_smooth, align = "center"),
        by = .(label, stage)]
    dt_long[, label := sub("STORAGE.", "", label)]

    return(dt_long)
}

# --------------------------------------------------------------------------------------------------

DIRS <- get_DIRS()

for (dir in DIRS) {
    dt <- try(get_cut_dt(dir), silent = TRUE)

    if (inherits(dt, "try-error")) {
        next
    }

    dt <- prepare_dt_plot(dt)
    dplot <- parse_stats_plot(dt)

    p <- ggplot(dplot) +
        geom_line(aes(summed_coef_index, coefficient_smooth, color = label)) +
        scale_color_discrete(name = "STORAGE") +
        labs(
            title = paste("Ordered Smoothe Cut Coefficients"),
            subtitle = paste("Case:", dir),
            x = "Ordered Cut Index",
            y = "Smoothed Coefficient Value"
        ) +
        facet_wrap(~ stage) +
        theme_bw()

    ggsave(
        filename = file.path("_plots", paste0("smooth_coefs_", dir, ".png")),
        plot = p,
        width = 10,
        height = 6
    )
}