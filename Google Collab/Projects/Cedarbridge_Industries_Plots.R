# ==============================================================================
# Cedarbridge Industries - Visualizations
# ------------------------------------------------------------------------------
# Question 1: How are salaries distributed, and how do they differ by
#             job level and department?                          -> Plots 1.1 - 1.5
# Question 2: Do department differences remain when we compare employees
#             at the same job level?                             -> Plots 2.1 - 2.4
# Question 3: How are tenure and performance rating related to salary?
#                                                                -> Plots 3.1 - 3.5
#
# Chart types used: histogram, box plot, bar, pie, heat map, line, area
# Plots marked (OPTIONAL) are extras; delete or skip them if you don't need them.
# ==============================================================================

# ---- 0. SETUP ----------------------------------------------------------------
pkgs <- c("ggplot2", "dplyr", "tidyr", "scales")
missing_pkgs <- pkgs[!pkgs %in% rownames(installed.packages())]
if (length(missing_pkgs) > 0) install.packages(missing_pkgs)   # installs only what is missing
invisible(lapply(pkgs, library, character.only = TRUE))

# Load data. If Cedarbridge_Industries is already in your R session, it is reused.
# Otherwise it is read from the CSV (change the path if the file is elsewhere).
if (!exists("Cedarbridge_Industries")) {
  Cedarbridge_Industries <- read.csv("Cedarbridge_Industries.csv",
                                     fileEncoding = "UTF-8-BOM",
                                     stringsAsFactors = FALSE)
}

# Folder where PNG copies of every plot are saved
out_dir <- "cedarbridge_plots"
dir.create(out_dir, showWarnings = FALSE)

save_plot <- function(p, name, w = 8, h = 5) {
  print(p)
  ggsave(file.path(out_dir, paste0(name, ".png")), p,
         width = w, height = h, dpi = 300, bg = "white")
}

# ---- 1. DATA PREPARATION -----------------------------------------------------
df <- Cedarbridge_Industries %>%
  mutate(
    # Blank department -> NA (dropped from department charts only)
    Department = ifelse(trimws(Department) == "", NA, Department),
    Job_Level  = factor(Job_Level, levels = c("Entry", "Intermediate", "Senior")),
    
    # Bands used for the "tenure / performance vs salary" charts (Question 3)
    Tenure_Band = cut(Tenure_Years,
                      breaks = c(0, 3, 6, 9, 12, Inf),
                      labels = c("0-3", "3-6", "6-9", "9-12", "12+"),
                      right = FALSE),
    Perf_Band   = cut(Performance_Rating,
                      breaks = c(0, 3.0, 3.5, 4.0, Inf),
                      labels = c("Below 3.0", "3.0-3.4", "3.5-3.9", "4.0+"),
                      right = FALSE)
  )

dept_df <- df %>% filter(!is.na(Department))        # known departments only
overall_mean   <- mean(df$Annual_Base_Salary_CAD)
overall_median <- median(df$Annual_Base_Salary_CAD)

# Consistent colours for job levels across all charts
level_cols <- c(Entry = "#4C78A8", Intermediate = "#F58518", Senior = "#54A24B")

theme_set(theme_minimal(base_size = 12) +
            theme(plot.title    = element_text(face = "bold"),
                  plot.subtitle = element_text(colour = "grey35")))


# ==============================================================================
# QUESTION 1: How are salaries distributed, and how do they differ by
#             job level and department?
# ==============================================================================

# ---- 1.1 HISTOGRAM: overall salary distribution (answers: "how distributed?") --
p1_1 <- ggplot(df, aes(x = Annual_Base_Salary_CAD)) +
  geom_histogram(binwidth = 10000, boundary = 0,
                 fill = "#598B82", colour = "white") +
  geom_vline(xintercept = overall_mean,   colour = "red",
             linewidth = 1, linetype = "dashed") +
  geom_vline(xintercept = overall_median, colour = "darkgreen",
             linewidth = 1, linetype = "dotted") +
  annotate("text", x = Inf, y = Inf, vjust = 1.6, hjust = 1.05, colour = "red",
           label = paste0("Mean: ", scales::dollar(overall_mean, accuracy = 1))) +
  annotate("text", x = Inf, y = Inf, vjust = 3.4, hjust = 1.05, colour = "darkgreen",
           label = paste0("Median: ", scales::dollar(overall_median, accuracy = 1))) +
  scale_x_continuous(labels = scales::dollar) +
  labs(title = "Distribution of Annual Base Salary",
       subtitle = paste0("All employees (n = ", nrow(df), ")"),
       x = "Annual base salary (CAD)", y = "Number of employees")
save_plot(p1_1, "1.1_salary_histogram")

# ---- 1.2 BOX PLOT: salary by job level (answers: "differ by job level?") -------
p1_2 <- ggplot(df, aes(x = Job_Level, y = Annual_Base_Salary_CAD, fill = Job_Level)) +
  geom_boxplot(width = 0.55, outlier.colour = "red", outlier.shape = 1) +
  stat_summary(fun = mean, geom = "point", shape = 23, size = 3, fill = "white") +
  scale_fill_manual(values = level_cols, guide = "none") +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = "Annual Base Salary by Job Level",
       subtitle = "White diamond = mean; line = median",
       x = "Job level", y = "Annual base salary (CAD)")
save_plot(p1_2, "1.2_salary_boxplot_by_level", w = 7)

# ---- 1.3 BAR CHART: mean salary by department, sorted (answers: "by department?")
dept_means <- dept_df %>%
  group_by(Department) %>%
  summarise(Mean = mean(Annual_Base_Salary_CAD), n = n(), .groups = "drop")

p1_3 <- ggplot(dept_means, aes(x = reorder(Department, -Mean), y = Mean)) +
  geom_col(fill = "#4C78A8", width = 0.7) +
  geom_hline(yintercept = mean(dept_df$Annual_Base_Salary_CAD),
             colour = "red", linetype = "dashed", linewidth = 1) +
  geom_text(aes(label = paste0(scales::dollar(Mean, accuracy = 1), "\n(n = ", n, ")")),
            vjust = -0.3, size = 3.3) +
  scale_y_continuous(labels = scales::dollar, expand = expansion(mult = c(0, 0.15))) +
  labs(title = "Average Annual Base Salary by Department",
       subtitle = "Dashed red line = company average (known departments only)",
       x = NULL, y = "Mean salary (CAD)")
save_plot(p1_3, "1.3_mean_salary_by_department", w = 9)

# ---- 1.4 PIE CHART (OPTIONAL): headcount by job level (workforce composition) --
level_counts <- df %>%
  count(Job_Level) %>%
  mutate(pct = n / sum(n),
         label = paste0(Job_Level, "\n", n, " (", scales::percent(pct, accuracy = 1), ")"))

p1_4 <- ggplot(level_counts, aes(x = "", y = n, fill = Job_Level)) +
  geom_col(width = 1, colour = "white") +
  coord_polar(theta = "y") +
  geom_text(aes(label = label), position = position_stack(vjust = 0.5),
            colour = "white", fontface = "bold", size = 3.6) +
  scale_fill_manual(values = level_cols, guide = "none") +
  labs(title = "Employees by Job Level") +
  theme_void() +
  theme(plot.title = element_text(face = "bold", hjust = 0.5))
save_plot(p1_4, "1.4_pie_job_level_mix", w = 5.5, h = 5.5)

# ---- 1.5 AREA CHART (OPTIONAL): salary density by job level -------------------
p1_5 <- ggplot(df, aes(x = Annual_Base_Salary_CAD, fill = Job_Level)) +
  geom_area(stat = "density", alpha = 0.55, position = "identity", colour = "white") +
  scale_fill_manual(values = level_cols, name = "Job level") +
  scale_x_continuous(labels = scales::dollar) +
  labs(title = "Salary Distribution by Job Level (Density)",
       subtitle = "How much do the salary ranges of the three levels overlap?",
       x = "Annual base salary (CAD)", y = "Density")
save_plot(p1_5, "1.5_salary_density_area_by_level")


# ==============================================================================
# QUESTION 2: Do department differences remain when we compare employees at
#             the same job level?
# ==============================================================================

# Mean salary and n for every department x level cell (used by 2.1 and 2.2)
cell_means <- dept_df %>%
  group_by(Department, Job_Level) %>%
  summarise(Mean = mean(Annual_Base_Salary_CAD), n = n(), .groups = "drop") %>%
  group_by(Job_Level) %>%
  mutate(Level_Avg = mean(dept_df$Annual_Base_Salary_CAD[dept_df$Job_Level == first(Job_Level)]),
         Diff = Mean - Level_Avg) %>%
  ungroup() %>%
  # alphabetical from the top of the heat maps
  mutate(Department = factor(Department, levels = rev(sort(unique(Department)))))

# ---- 2.1 HEAT MAP: mean salary, department x job level (= your Table 3) -------
p2_1 <- ggplot(cell_means, aes(x = Job_Level, y = Department, fill = Mean)) +
  geom_tile(colour = "white", linewidth = 1) +
  geom_text(aes(label = paste0(scales::dollar(Mean, accuracy = 1), "\nn = ", n)), size = 3.4) +
  scale_fill_gradient(low = "#DEEBF7", high = "#3182BD", labels = scales::dollar,
                      name = "Mean salary") +
  labs(title = "Mean Salary by Department and Job Level",
       subtitle = "Read down a column to compare departments at the same level",
       x = "Job level", y = NULL)
save_plot(p2_1, "2.1_heatmap_mean_salary_dept_by_level")

# ---- 2.2 DIVERGING HEAT MAP: gap vs level average (= your Table 4) ------------
# Blue = department pays MORE than the company average for that level;
# red = pays LESS. Values near zero mean department differences mostly vanish
# once job level is held constant.
p2_2 <- ggplot(cell_means, aes(x = Job_Level, y = Department, fill = Diff)) +
  geom_tile(colour = "white", linewidth = 1) +
  geom_text(aes(label = paste0(ifelse(Diff >= 0, "+", "-"), scales::dollar(abs(Diff), accuracy = 1))),
            size = 3.6) +
  scale_fill_gradient2(low = "#D73027", mid = "white", high = "#4575B4",
                       midpoint = 0, labels = scales::dollar, name = "Difference") +
  labs(title = "Salary Gap vs. Company Average at the Same Job Level",
       subtitle = "Do department differences remain after controlling for job level?",
       x = "Job level", y = NULL)
save_plot(p2_2, "2.2_heatmap_gap_vs_level_average")

# ---- 2.3 100% STACKED BAR: job level mix by department ------------------------
# Explains WHY some departments have a higher overall average (more Seniors?)
mix <- dept_df %>% count(Department, Job_Level)

p2_3 <- ggplot(mix, aes(x = Department, y = n, fill = Job_Level)) +
  geom_col(position = "fill", width = 0.7) +
  geom_text(aes(label = n), position = position_fill(vjust = 0.5),
            colour = "white", fontface = "bold") +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = level_cols, name = "Job level") +
  labs(title = "Job Level Mix by Department",
       subtitle = "A higher share of Seniors lifts a department's average salary",
       x = NULL, y = "Share of department headcount")
save_plot(p2_3, "2.3_stacked_bar_level_mix_by_dept", w = 9)

# ---- 2.4 GROUPED BAR (OPTIONAL): mean salary by department, split by level ----
p2_4 <- ggplot(cell_means, aes(x = Department, y = Mean, fill = Job_Level)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  scale_y_continuous(labels = scales::dollar, expand = expansion(mult = c(0, 0.08))) +
  scale_fill_manual(values = level_cols, name = "Job level") +
  labs(title = "Mean Salary by Department and Job Level",
       subtitle = "Compare bars of the same colour across departments",
       x = NULL, y = "Mean salary (CAD)")
save_plot(p2_4, "2.4_grouped_bar_salary_dept_level", w = 10)


# ==============================================================================
# QUESTION 3: How are tenure and performance rating related to salary?
# ==============================================================================

# ---- 3.1 LINE CHART: mean salary by tenure band, one line per job level -------
# (answers: "tenure vs salary" - does salary rise with tenure within a level?)
tenure_lines <- df %>%
  filter(!is.na(Tenure_Band)) %>%
  group_by(Tenure_Band, Job_Level) %>%
  summarise(Mean = mean(Annual_Base_Salary_CAD), n = n(), .groups = "drop")

p3_1 <- ggplot(tenure_lines, aes(x = Tenure_Band, y = Mean,
                                 colour = Job_Level, group = Job_Level)) +
  geom_line(linewidth = 1.2) +
  geom_point(aes(size = n)) +
  scale_colour_manual(values = level_cols, name = "Job level") +
  scale_size_continuous(range = c(2, 6), name = "Employees (n)") +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = "Mean Salary by Tenure Band and Job Level",
       subtitle = "Rising line = salary grows with tenure within that job level",
       x = "Tenure (years)", y = "Mean salary (CAD)",
       caption = "Employees with missing tenure are excluded. Point size = group size.")
save_plot(p3_1, "3.1_line_salary_by_tenure_band")

# ---- 3.2 BOX PLOT (OPTIONAL): salary spread within each tenure band -----------
p3_2 <- df %>%
  filter(!is.na(Tenure_Band)) %>%
  ggplot(aes(x = Tenure_Band, y = Annual_Base_Salary_CAD)) +
  geom_boxplot(fill = "#9ECAE1", width = 0.6, outlier.colour = "red") +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = "Salary Spread by Tenure Band",
       x = "Tenure (years)", y = "Annual base salary (CAD)")
save_plot(p3_2, "3.2_boxplot_salary_by_tenure_band")

# ---- 3.3 LINE + BAR: mean salary by performance band, per job level -----------
# (answers: "performance vs salary" - do higher performers earn more?)
perf_lines <- df %>%
  filter(!is.na(Perf_Band)) %>%
  group_by(Perf_Band, Job_Level) %>%
  summarise(Mean = mean(Annual_Base_Salary_CAD), n = n(), .groups = "drop")

p3_3 <- ggplot(perf_lines, aes(x = Perf_Band, y = Mean,
                               colour = Job_Level, group = Job_Level)) +
  geom_line(linewidth = 1.2) +
  geom_point(aes(size = n)) +
  scale_colour_manual(values = level_cols, name = "Job level") +
  scale_size_continuous(range = c(2, 6), name = "Employees (n)") +
  scale_y_continuous(labels = scales::dollar) +
  labs(title = "Mean Salary by Performance Band and Job Level",
       subtitle = "Rising line = higher-rated employees earn more within that job level",
       x = "Performance rating", y = "Mean salary (CAD)",
       caption = "Employees with missing performance rating are excluded.")
save_plot(p3_3, "3.3_line_salary_by_performance_band")

# ---- 3.4 HEAT MAP: mean salary by tenure band x performance band --------------
# (both predictors on one chart)
tp_cells <- df %>%
  filter(!is.na(Tenure_Band), !is.na(Perf_Band)) %>%
  group_by(Tenure_Band, Perf_Band) %>%
  summarise(Mean = mean(Annual_Base_Salary_CAD), n = n(), .groups = "drop")

p3_4 <- ggplot(tp_cells, aes(x = Tenure_Band, y = Perf_Band, fill = Mean)) +
  geom_tile(colour = "white", linewidth = 1) +
  geom_text(aes(label = paste0(scales::dollar(Mean, accuracy = 1), "\nn = ", n)), size = 3.3) +
  scale_fill_gradient(low = "#FEE8C8", high = "#E34A33", labels = scales::dollar,
                      name = "Mean salary") +
  labs(title = "Mean Salary by Tenure and Performance",
       subtitle = "Darker cells = higher mean salary; look for a pattern across rows and columns",
       x = "Tenure (years)", y = "Performance rating")
save_plot(p3_4, "3.4_heatmap_salary_tenure_x_performance")

# ---- 3.5 AREA CHART (OPTIONAL): job level mix across tenure bands -------------
# (are longer-tenured employees more senior?)
mix_tenure <- df %>%
  filter(!is.na(Tenure_Band)) %>%
  count(Tenure_Band, Job_Level) %>%
  group_by(Tenure_Band) %>%
  mutate(Share = n / sum(n)) %>%
  ungroup()

p3_5 <- ggplot(mix_tenure, aes(x = Tenure_Band, y = Share,
                               fill = Job_Level, group = Job_Level)) +
  geom_area(alpha = 0.85, colour = "white") +
  scale_y_continuous(labels = scales::percent, expand = c(0, 0)) +
  scale_fill_manual(values = level_cols, name = "Job level") +
  labs(title = "Job Level Mix Across Tenure Bands",
       subtitle = "Do longer-tenured employees hold more senior roles?",
       x = "Tenure (years)", y = "Share of employees")
save_plot(p3_5, "3.5_area_level_mix_by_tenure_band")


# ---- 4. SUPPORTING STATISTICS FOR QUESTION 3 (from your original script) ------
# Report these next to the Q3 charts so the numbers back up the visuals.
cat("\n--- Tenure vs salary ---\n")
print(cor.test(df$Tenure_Years, df$Annual_Base_Salary_CAD))
cat("\n--- Performance vs salary ---\n")
print(cor.test(df$Performance_Rating, df$Annual_Base_Salary_CAD))

cat("\nAll plots saved in folder:", normalizePath(out_dir), "\n")


dept_means <- dept_df %>%
  group_by(Department) %>%
  summarise(Mean = mean(Annual_Base_Salary_CAD), n = n(), .groups = "drop")

p1_3 <- ggplot(dept_means, aes(x = Mean, y = reorder(Department, Mean))) +   # highest on top
  geom_col(fill = "#598B82", width = 0.7) +
  geom_vline(xintercept = mean(dept_df$Annual_Base_Salary_CAD),
             colour = "red", linetype = "dashed", linewidth = 1) +
  geom_text(aes(label = paste0(scales::dollar(Mean, accuracy = 1), "  (n = ", n, ")")),
            hjust = -0.1, size = 3.3) +
  scale_x_continuous(labels = scales::dollar, expand = expansion(mult = c(0, 0.25))) +
  labs(title = "Average Annual Base Salary by Department",
       subtitle = "Dashed red line = company average (known departments only)",
       x = "Mean salary (CAD)", y = NULL)

save_plot(p1_3, "1.3_mean_salary_by_department", w = 9)


