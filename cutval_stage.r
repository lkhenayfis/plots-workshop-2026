library(arrow)
library(data.table)
library(ggplot2)

source("utils.r")

parse_stats_plot <- function(dt) {

    dt_stats <- dt[, .(
        mean = mean(coefficient),
        min = min(coefficient),
        max = max(coefficient),
        q1 = quantile(coefficient, .025),
        q2 = quantile(coefficient, 0.25),
        q3 = quantile(coefficient, 0.75),
        q4 = quantile(coefficient, 0.975)
    ), by = .(case, stage, label)]

    return(dt_stats)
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
        geom_line(aes(stage, mean), color = "blue") +
        geom_ribbon(aes(x = stage, ymin = q2, ymax = q3, fill = "50%"), alpha = 0.2) +
        geom_ribbon(aes(x = stage, ymin = q1, ymax = q4, fill = "95%"), alpha = 0.2) +
        scale_x_continuous(breaks = seq(1, max(dplot$stage), by = 1)) +
        scale_fill_manual(name = "Quantile Range",
            labels = c("50%", "95%"), values = c("50%" = "grey20", "95%" = "skyblue3")) +
        facet_wrap(~ label) +
        labs(
            title = paste("Evolution of cut coefficients"),
            subtitle = paste("Case:", dir),
            x = "Stage",
            y = "Coefficient Value"
        ) +
        theme_bw()

    ggsave(
        filename = file.path("_plots", paste0("cuts_coefs_", dir, ".png")),
        plot = p,
        width = 10,
        height = 6
    )
}