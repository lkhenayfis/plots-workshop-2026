library(arrow)
library(data.table)
library(ggplot2)
library(ggnewscale)

dat <- as.data.table(read_parquet("4ree_reservoir/out/policy/cuts.parquet"))

dat_sub <- dat[state_variable_name == "STORAGE"]
dat_sub[, label := paste0(state_variable_name, "=", state_variable_id)]

dat_sub_wide <- dcast(dat_sub, stage + cut_index ~ label, value.var = "coefficient")

ggplot(dat_sub) +
    geom_boxplot(aes(group = stage, y = coefficient)) +
    facet_wrap(~ label)


cut_vars <- dat_sub[stage %between% c(3, 10), var(coefficient), by = .(stage, cut_index)]

dat_wide <- dcast(dat_sub, stage + cut_index ~ label, value.var = "coefficient")

# use matshow to visualize dat_sub_wide as a matrix, fixing stage == 7
dat_stage7 <- dat_wide[stage == 2]

# Calculate sum of coefficients for sorting
dat_stage7[, coef_sum := rowSums(.SD), .SDcols = patterns("STORAGE")]
setorder(dat_stage7, coef_sum)
dat_stage7[, cut_index_ordered := 1:.N]

# Prepare data for line plot
dat_stage7_long <- melt(dat_stage7, id.vars = c("stage", "cut_index", "cut_index_ordered", "coef_sum"), 
    variable.name = "state_variable", value.name = "coefficient")

ggplot(dat_stage7_long, aes(x = cut_index_ordered, y = coefficient, color = state_variable)) +
    geom_line(linewidth = 0.8) +
    scale_color_viridis_d(option = "turbo") +
    labs(title = "Coefficients by Cut Index - Stage 7 (sorted by sum)",
         x = "Cut Index (ordered by sum)", 
         y = "Coefficient",
         color = "State Variable") +
    theme_minimal() +
    theme(legend.position = "bottom")

# Moving average plot
library(zoo)
window_size <- 20  # Adjust window size as needed

dat_stage7_ma <- dat_stage7_long[, .(
    cut_index_ordered,
    coefficient_ma = rollmean(coefficient, k = window_size, fill = NA, align = "center")
), by = state_variable]

ggplot(dat_stage7_ma, aes(x = cut_index_ordered, y = coefficient_ma, color = state_variable)) +
    geom_line(linewidth = 0.8) +
    scale_color_viridis_d(option = "turbo") +
    labs(title = paste0("Moving Average of Coefficients - Stage 7 (window = ", window_size, ")"),
         x = "Cut Index (ordered by sum)", 
         y = "Coefficient (MA)",
         color = "State Variable") +
    theme_minimal() +
    theme(legend.position = "bottom")
