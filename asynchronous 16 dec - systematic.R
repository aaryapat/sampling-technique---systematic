# ============================================================
# SAMPLE SIZE DETERMINATION & DOE PLOT
# Population Mean with Subgroups, Bias, Cost & Time
# ============================================================

library(dplyr)
library(ggplot2)

set.seed(123)

# ------------------------------------------------------------
# 1. POPULATION DATA (same as given earlier)
# ------------------------------------------------------------
population <- data.frame(
  worker_id = 1:20,
  production = c(45, 38, 52, 41, 48, 43, 55, 39, 47, 42,
                 50, 44, 46, 40, 53, 37, 49, 41, 51, 36),
  department = rep(LETTERS[1:5], each = 4)
)

# ------------------------------------------------------------
# 2. SUBGROUP (STRATUM) LEVEL INFORMATION
# ------------------------------------------------------------
subgroup_info <- population %>%
  group_by(department) %>%
  summarise(
    Nh = n(),
    Sh = sd(production),
    Sh2 = var(production)
  )

N <- sum(subgroup_info$Nh)
L <- nrow(subgroup_info)

subgroup_info$Wh <- subgroup_info$Nh / N

cat("\nSUBGROUP INFORMATION:\n")
print(subgroup_info)

# ------------------------------------------------------------
# 3. SAMPLING PARAMETERS
# ------------------------------------------------------------
z <- 1.96      # 95% confidence
B <- 1.5       # allowable sampling bias / margin of error

# Expected cost and time per subgroup
subgroup_info$cost <- c(5, 6, 4, 7, 5)
subgroup_info$time <- c(10, 12, 9, 14, 11)

# Combined survey effort
subgroup_info$effort <- subgroup_info$cost * subgroup_info$time

# ------------------------------------------------------------
# 4. REQUIRED SAMPLE SIZE (OPTIMISED DESIGN)
# ------------------------------------------------------------
# Formula:
# n = (z^2 * (sum Wh * Sh * sqrt(ch * th))^2) / B^2

numerator <- sum(subgroup_info$Wh * subgroup_info$Sh * sqrt(subgroup_info$effort))
n_required <- ceiling((z^2 * numerator^2) / (B^2))

cat("\nREQUIRED TOTAL SAMPLE SIZE:", n_required, "\n")

# Subgroup-wise allocation
alloc_factor <- with(subgroup_info, Nh * Sh / sqrt(effort))
subgroup_info$n_allocated <- ceiling(n_required * alloc_factor / sum(alloc_factor))

cat("\nSUBGROUP-WISE SAMPLE ALLOCATION:\n")
print(subgroup_info[, c("department", "n_allocated")])

# ------------------------------------------------------------
# 5. DESIGN OF EXPERIMENT (DOE DATA FRAME)
# ------------------------------------------------------------
doe_design <- subgroup_info %>%
  select(department, Nh, n_allocated, cost, time)

cat("\nDESIGN OF THE EXPERIMENT:\n")
print(doe_design)

# ------------------------------------------------------------
# 6. DOE VISUALIZATION
# ------------------------------------------------------------

# Plot 1: Sample allocation across subgroups
ggplot(doe_design, aes(x = department, y = n_allocated, fill = department)) +
  geom_bar(stat = "identity") +
  labs(
    title = "Design of Experiment: Sample Allocation by Subgroup",
    x = "Subgroup (Department)",
    y = "Allocated Sample Size"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

# Plot 2: Cost–Time tradeoff visualization
ggplot(doe_design, aes(x = cost, y = time, size = n_allocated, label = department)) +
  geom_point(color = "blue", alpha = 0.7) +
  geom_text(vjust = -1) +
  labs(
    title = "Design of Experiment: Cost–Time–Sample Size Tradeoff",
    x = "Cost per Unit",
    y = "Time per Unit",
    size = "Sample Size"
  ) +
  theme_minimal()

# ------------------------------------------------------------
# 7. INTERPRETATION OUTPUT
# ------------------------------------------------------------
cat("\nINTERPRETATION:\n")
cat("- Required sample size is determined by allowable bias, variability,\n")
cat("  number of subgroups, and survey cost–time constraints.\n")
cat("- Subgroups with higher variability and lower effort receive more samples.\n")
cat("- The DOE plots visualize how resources are optimally allocated.\n")
