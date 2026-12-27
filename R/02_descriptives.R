###############################################################################
# 02_descriptives.R
#
#   Part 1  Sample sizes quoted in the text
#   Part 2  Table A1: characteristics of respondents, fare first vs tax first
#   Part 3  Table A2: respondents by payment level and travel frequency
#   Part 4  Figure 2: votes against the investment when both amounts are zero
#   Part 5  Figure 3: tax minus fare by travel frequency and payment level
#
# Every table and figure follows the same steps: select the variables, check
# them, calculate the statistics, rename, and write the table or the figure.
#
# Input:  data/processed/echoes_votes.rds (from 01_data.R)
# Output: output/tables/, paper/figures/02-ballots.png and paper/figures/Figure3-A (PNG and PDF)
###############################################################################
# Run R/00_setup.R first (loads all packages), or run everything with masterfile.R.

df <- readRDS("data/processed/echoes_votes.rds")

# Thousands separator for the tables: 1234 -> "1,234"
format_n <- function(x) format(x, big.mark = ",", trim = TRUE)


###############################################################################
# Part 1: Sample sizes
###############################################################################

# ---- 1.1 Count respondents ----
sample_flow <- data.frame(
  quantity = c("all", "zero", "positive", "zero_fare_first", "zero_tax_first", "all_fare_first", "all_tax_first"),
  n = c(nrow(df),
        sum(df$zero_arm),
        sum(!df$zero_arm),
        sum(df$zero_arm & df$tax_first == 0),
        sum(df$zero_arm & df$tax_first == 1),
        sum(df$tax_first == 0),
        sum(df$tax_first == 1)))


###############################################################################
# Part 2: Table A1, characteristics by order of the proposals
###############################################################################
# The order was random, so the two groups should look alike.

# ---- 2.1 Select the variables ----
df_table_a1 <- df %>%
  transmute(zero_arm,
            tax_first,
            age_18_34     = as.numeric(age == 2),
            age_35_44     = as.numeric(age == 3),
            age_45_54     = as.numeric(age == 4),
            age_55        = as.numeric(age == 5),
            female        = as.numeric(gender == 2),
            university    = as.numeric(education == 4),
            employed      = as.numeric(employment %in% c(1, 2, 3)),
            retired       = as.numeric(employment == 4),
            income_low    = income_low,
            village       = as.numeric(rural == 2),
            social_status = social_status,
            econ          = econ,
            social        = social)



# ---- 2.3 Mean, SD and Welch t-test for each characteristic ----
table_a1 <- df_table_a1 %>%
  pivot_longer(cols = -c(zero_arm, tax_first), names_to = "variable", values_to = "value") %>%
  group_by(zero_arm, variable) %>%
  summarise(mean_fare_first = mean(value[tax_first == 0]),
            sd_fare_first   = sd(value[tax_first == 0]),
            mean_tax_first  = mean(value[tax_first == 1]),
            sd_tax_first    = sd(value[tax_first == 1]),
            p_value         = t.test(value[tax_first == 1], value[tax_first == 0])$p.value,
            .groups = "drop")

# ---- 2.4 Rename the characteristics ----
labels_a1 <- c(age_18_34     = "Age 18--34",
               age_35_44     = "Age 35--44",
               age_45_54     = "Age 45--54",
               age_55        = "Age 55+",
               female        = "Female",
               university    = "University or college degree",
               employed      = "Employed or self-employed",
               retired       = "Retired",
               income_low    = "Income below threshold",
               village       = "Village or small town",
               social_status = "Subjective social status",
               econ          = "Economic left--right position",
               social        = "Social left--right position")

table_a1 <- table_a1 %>%
  mutate(order = match(variable, names(labels_a1)),
         label = labels_a1[variable]) %>%
  arrange(order)

# ---- 2.5 Format: "mean (SD) & mean (SD) & p" ----
table_a1 <- table_a1 %>%
  mutate(cell = sprintf("%.2f (%.2f) & %.2f (%.2f) & %s",
                        mean_fare_first, sd_fare_first, mean_tax_first, sd_tax_first,
                        sub("^0", "", sprintf("%.3f", p_value))))

# One row per characteristic, zero amounts on the left and positive amounts on the right
rows_a1 <- table_a1 %>%
  mutate(sample = ifelse(zero_arm, "zero", "positive")) %>%
  select(order, label, sample, cell) %>%
  pivot_wider(names_from = sample, values_from = cell) %>%
  arrange(order) %>%
  mutate(row = paste0(label, " & ", zero, " & ", positive, " \\\\"))

n_a1 <- df_table_a1 %>% count(zero_arm, tax_first)
print(n_a1)
row_n_a1 <- paste0("Respondents & ",
                   format_n(n_a1$n[n_a1$zero_arm  & n_a1$tax_first == 0]), " & ",
                   format_n(n_a1$n[n_a1$zero_arm  & n_a1$tax_first == 1]), " & & ",
                   format_n(n_a1$n[!n_a1$zero_arm & n_a1$tax_first == 0]), " & ",
                   format_n(n_a1$n[!n_a1$zero_arm & n_a1$tax_first == 1]), " &\\\\")

# ---- 2.6 Write the LaTeX table ----
writeLines(c(
  "\\begin{tabular}{@{}lrrrrrr@{}}",
  "\\toprule",
  "& \\multicolumn{3}{c}{Both increases zero} & \\multicolumn{3}{c}{Both increases positive}\\\\",
  "\\cmidrule(lr){2-4}\\cmidrule(l){5-7}",
  "Characteristic & Fare first & Tax first & $p$ & Fare first & Tax first & $p$\\\\",
  "\\midrule",
  rows_a1$row[1:10],     # shares
  "\\midrule",
  rows_a1$row[11:13],    # five-point scales
  "\\midrule",
  row_n_a1,
  "\\bottomrule",
  "\\end{tabular}"), "output/tables/tableA1_baseline.tex")


###############################################################################
# Part 3: Table A2, respondents by payment level and travel frequency
###############################################################################

# ---- 3.1 Select the respondents ----
# Local public transport, and the same rank for the fare and the tax amount
df_table_a2 <- df %>%
  filter(!is.na(use), fare_rank == tax_rank) %>%
  select(id, rank = fare_rank, use)


# ---- 3.3 Count respondents ----
table_a2 <- df_table_a2 %>%
  count(rank, use) %>%
  pivot_wider(names_from = use, values_from = n) %>%
  rename(rare = Rare, occasional = `1-4 trips`, frequent = `5+ trips`) %>%
  mutate(total = rare + occasional + frequent)

# ---- 3.4 Add the amounts in euro ----
# Germany (country 11) received the standard euro amounts
amounts_euro <- df %>%
  filter(country == 11, fare_rank == tax_rank) %>%
  distinct(rank = fare_rank, fare_bid, tax_bid) %>%
  arrange(rank)
stopifnot(nrow(amounts_euro) == 6)

table_a2 <- table_a2 %>% left_join(amounts_euro, by = "rank")
print(table_a2)

# ---- 3.5 Format and write the LaTeX table ----
rows_a2 <- table_a2 %>%
  mutate(label = ifelse(rank == 0, "Zero", rank),
         row = paste0(label, " & ", sprintf("%.2f", fare_bid), " & ", tax_bid, " & ",
                      format_n(rare), " & ", format_n(occasional), " & ", format_n(frequent), " & ",
                      format_n(total), "\\\\"))

row_total_a2 <- paste0("Total & & & ", format_n(sum(table_a2$rare)), " & ", format_n(sum(table_a2$occasional)), " & ",
                       format_n(sum(table_a2$frequent)), " & ", format_n(sum(table_a2$total)), "\\\\")

writeLines(c(
  "\\begin{tabular*}{\\linewidth}{@{\\extracolsep{\\fill}}lrrrrrr@{}}",
  "\\toprule",
  " & \\multicolumn{2}{c}{Euro-area amounts (EUR)} & \\multicolumn{3}{c}{Trips per week} &\\\\",
  "\\cmidrule(lr){2-3}\\cmidrule(lr){4-6}",
  "Rank & Fare per trip & Monthly tax & Rarely & 1--4 & 5 or more & Total\\\\",
  "\\midrule",
  rows_a2$row,
  "\\midrule",
  row_total_a2,
  "\\bottomrule",
  "\\end{tabular*}"), "output/tables/tableA2_levels.tex")


###############################################################################
# Part 4: Figure 2, votes against the investment when both amounts are zero
###############################################################################

# ---- 4.1 Select the variables ----
# Each respondent voted twice, so we stack the first and the second ballot
df_first_ballot <- df %>%
  filter(zero_arm) %>%
  transmute(id, ballot = "First ballot",
            proposal = ifelse(tax_first == 1, "Tax", "Fare"),
            no       = ifelse(tax_first == 1, tax_no, fare_no))

df_second_ballot <- df %>%
  filter(zero_arm) %>%
  transmute(id, ballot = "Second ballot",
            proposal = ifelse(tax_first == 1, "Fare", "Tax"),
            no       = ifelse(tax_first == 1, fare_no, tax_no))

df_figure_2 <- bind_rows(df_first_ballot, df_second_ballot) %>%
  mutate(ballot   = factor(ballot, levels = c("First ballot", "Second ballot")),
         proposal = factor(proposal, levels = c("Fare", "Tax")))

# ---- 4.2 Mean, SD and 95% confidence interval ----
table_figure_2 <- df_figure_2 %>%
  group_by(ballot, proposal) %>%
  summarise(n      = n(),
            votes  = sum(no),
            mean   = mean(no),
            sd     = sd(no),
            .groups = "drop") %>%
  mutate(se    = sqrt(mean * (1 - mean) / n),     # standard error of a proportion
         lower = mean - qnorm(0.975) * se,
         upper = mean + qnorm(0.975) * se)


# ---- 4.3 Compare fare and tax on each ballot ----
# Within a ballot the two bars are different respondents, so the groups are
# independent. We test two proportions and correct for two tests (Holm).
test_first  <- prop.test(table_figure_2$votes[1:2], table_figure_2$n[1:2], correct = FALSE)
test_second <- prop.test(table_figure_2$votes[3:4], table_figure_2$n[3:4], correct = FALSE)


tests_figure_2 <- data.frame(
  ballot   = factor(c("First ballot", "Second ballot"), levels = c("First ballot", "Second ballot")),
  p_value  = c(test_first$p.value, test_second$p.value)) %>%
  mutate(p_holm = p.adjust(p_value, method = "holm"),
         stars  = case_when(p_holm < .001 ~ "***", p_holm < .01 ~ "**", p_holm < .05 ~ "*", TRUE ~ "ns"),
         # height of the bracket: above the higher of the two error bars
         y      = c(max(table_figure_2$upper[1:2]), max(table_figure_2$upper[3:4])) * 100 + 1.9)
print(tests_figure_2)

# ---- 4.4 Rename for the figure ----
table_figure_2 <- table_figure_2 %>%
  mutate(percent       = 100 * mean,
         percent_lower = 100 * lower,
         percent_upper = 100 * upper,
         label         = sprintf("%.1f%%", percent))
print(as.data.frame(table_figure_2), digits = 3)

# ---- 4.5 Draw the figure ----
# Blue for the fare and ochre for the tax in all figures (Wes Anderson, Darjeeling2)
colours_proposal <- c(Fare = "#046C9A", Tax = "#D69C4E")

figure_2 <- ggplot(table_figure_2, aes(x = proposal, y = percent)) +
  geom_col(aes(fill = proposal), width = 0.85, colour = "#22313B", linewidth = 0.2) +
  geom_errorbar(aes(ymin = percent_lower, ymax = percent_upper), width = 0.14, linewidth = 0.45, colour = "#22313B") +
  geom_text(aes(y = percent_upper, label = label), vjust = -0.8, size = 3.9, fontface = "bold", family = "Arial", colour = "#22313B") +
  # brackets with the result of the test
  geom_segment(data = tests_figure_2, aes(x = 1, xend = 2, y = y, yend = y), linewidth = 0.4, colour = "#22313B") +
  geom_segment(data = tests_figure_2, aes(x = 1, xend = 1, y = y, yend = y - 0.5), linewidth = 0.4, colour = "#22313B") +
  geom_segment(data = tests_figure_2, aes(x = 2, xend = 2, y = y, yend = y - 0.5), linewidth = 0.4, colour = "#22313B") +
  geom_text(data = tests_figure_2, aes(x = 1.5, y = y, label = stars), vjust = -0.1, size = 4.8, fontface = "bold", family = "Arial", colour = "#22313B") +
  facet_wrap(~ ballot, strip.position = "bottom") +
  scale_fill_manual(values = colours_proposal, name = NULL) +
  scale_x_discrete(expand = expansion(add = 0.95)) +
  scale_y_continuous(breaks = seq(0, 20, 5), limits = c(0, 21), expand = c(0, 0)) +
  labs(x = NULL, y = "Votes against the investment (%)") +
  theme_minimal(base_size = 11, base_family = "Arial") +
  theme(panel.grid.major.x = element_blank(),
        panel.grid.minor   = element_blank(),
        panel.grid.major.y = element_line(colour = "#DFE5E8", linewidth = 0.4),
        panel.spacing      = unit(0, "pt"),
        strip.placement    = "outside",
        axis.line.x        = element_line(colour = "#536470", linewidth = 0.4),
        axis.text.x        = element_blank(),
        axis.text.y        = element_text(colour = "#536470", size = 11),
        axis.title.y       = element_text(colour = "#22313B", face = "bold", margin = margin(r = 10)),
        strip.text         = element_text(colour = "#22313B", face = "bold", size = 11),
        legend.position    = "bottom",
        legend.text        = element_text(colour = "#22313B", size = 11, margin = margin(l = 5, r = 25)),
        legend.key.size    = unit(12, "pt"),
        plot.margin        = margin(8, 12, 4, 8))
if (interactive()) print(figure_2)   # show the figure in RStudio

# ---- 4.6 Save the figure ----
ggsave("paper/figures/02-ballots.png", figure_2, device = ragg::agg_png,
       width = 1200 / 144, height = 655 / 144, dpi = 300, bg = "white")


###############################################################################
# Part 5: Figure 3, tax minus fare by travel frequency and payment level
###############################################################################

# ---- 5.1 Select the variables ----
# Respondents with local public transport whose fare and tax amount have the same
# rank. "difference" compares the two votes of the same person:
#   +1 = rejects only the tax, 0 = same vote twice, -1 = rejects only the fare
df_figure_3 <- df %>%
  filter(!is.na(use), fare_rank == tax_rank) %>%
  transmute(id, rank = fare_rank, use, tax_first, fare_no, tax_no,
            difference = tax_no - fare_no)

# Are the groups large enough? The smallest one has 483 respondents.
table(df_figure_3$rank, df_figure_3$use)

# ---- 5.2 Mean, SD and 95% confidence interval ----
# Mean of the difference = tax rejection rate minus fare rejection rate. Because we
# take the difference within a person, the SD accounts for the two votes being paired.
table_figure_3 <- df_figure_3 %>%
  group_by(use, rank) %>%
  summarise(n         = n(),
            tax_only  = sum(difference == 1),
            fare_only = sum(difference == -1),
            mean      = mean(difference),
            sd        = sd(difference),
            .groups   = "drop") %>%
  mutate(se    = sd / sqrt(n),
         lower = mean - qnorm(0.975) * se,
         upper = mean + qnorm(0.975) * se)

# ---- 5.3 Rename and convert to percentage points ----
table_figure_3 <- table_figure_3 %>%
  mutate(group = recode_factor(use,
                               "Rare"      = "Rare users",
                               "1-4 trips" = "Occasional users",
                               "5+ trips"  = "Frequent users"),
         pp       = 100 * mean,
         pp_lower = 100 * lower,
         pp_upper = 100 * upper)

table_figure_3 %>%
  transmute(group = as.integer(group), rank, n, tax_only, fare_only, pp, lower = pp_lower, upper = pp_upper) %>%
  write.csv("output/tables/figure3_cells.csv", row.names = FALSE)

# ---- 5.4 Draw the figure ----
# Colours: Wes Anderson, Rushmore. Blue and ochre stay reserved for fare and tax.
colours_groups <- c("Rare users" = "#0B775E", "Occasional users" = "#F2300F", "Frequent users" = "#35274A")
shapes_groups  <- c("Rare users" = 16, "Occasional users" = 15, "Frequent users" = 17)

# Euro amounts below the axis
amounts <- data.frame(rank  = 0:5,
                      label = c("\u20ac0 / \u20ac0", "\u20ac0.25 / \u20ac2", "\u20ac0.50 / \u20ac4",
                                "\u20ac1 / \u20ac6", "\u20ac3.50 / \u20ac15", "\u20ac5 / \u20ac20"))

dodge <- position_dodge(width = 0.48)

figure_3 <- ggplot(table_figure_3, aes(x = rank, y = pp, colour = group, shape = group)) +
  annotate("rect", xmin = -0.5, xmax = 0.5, ymin = -26, ymax = 18, fill = "#F2F4F5") +         # zero amounts
  geom_segment(data = data.frame(y = seq(-25, 15, 5)), aes(x = -0.5, xend = 5.5, y = y, yend = y),
               inherit.aes = FALSE, colour = "#DDE2E5", linewidth = 0.25) +
  annotate("segment", x = -0.5, xend = 5.5, y = 0, yend = 0, colour = "#404952", linewidth = 0.5) +
  geom_line(position = dodge, linetype = "43", linewidth = 0.42, alpha = 0.8) +
  geom_errorbar(aes(ymin = pp_lower, ymax = pp_upper), position = dodge, width = 0.24, linewidth = 0.4, show.legend = FALSE) +
  geom_point(position = dodge, size = 2) +
  # labels below the axis
  geom_text(data = amounts, aes(x = rank, y = -30.6, label = label), inherit.aes = FALSE, size = 2.8, family = "Arial", colour = "#24313B") +
  annotate("text", x = 2.5, y = -33.1, label = "Fare per trip / monthly tax in euro-area countries", size = 2.8, family = "Arial", colour = "#465866") +
  # how to read the direction
  annotate("segment", x = 5.62, xend = 5.62, y =  1, yend =  4.7, colour = "#465866", linewidth = 0.45, arrow = arrow(length = unit(3.5, "pt"))) +
  annotate("segment", x = 5.62, xend = 5.62, y = -1, yend = -4.7, colour = "#465866", linewidth = 0.45, arrow = arrow(length = unit(3.5, "pt"))) +
  annotate("text", x = 5.73, y =  3, label = "Greater opposition\nto the tax",  hjust = 0, size = 2.75, lineheight = 0.95, family = "Arial", colour = "#24313B") +
  annotate("text", x = 5.73, y = -3, label = "Greater opposition\nto the fare", hjust = 0, size = 2.75, lineheight = 0.95, family = "Arial", colour = "#24313B") +
  scale_colour_manual(values = colours_groups, name = NULL) +
  scale_shape_manual(values = shapes_groups, name = NULL) +
  scale_x_continuous(breaks = 0:5, labels = c("Zero", 1:5)) +
  scale_y_continuous(breaks = seq(-25, 15, 5), labels = function(v) ifelse(v > 0, paste0("+", v), v)) +
  coord_cartesian(xlim = c(-0.5, 5.5), ylim = c(-26, 18), expand = FALSE, clip = "off") +
  labs(x = "Payment level", y = "Difference in rejection rates (percentage points)") +
  theme_minimal(base_size = 9, base_family = "Arial") +
  theme(panel.grid       = element_blank(),
        axis.text.x      = element_text(colour = "#24313B", face = "bold", size = 9, margin = margin(t = 5)),
        axis.text.y      = element_text(colour = "#465866", size = 8.2),
        axis.title.x     = element_text(colour = "#24313B", face = "bold", size = 9, margin = margin(t = 28)),
        axis.title.y     = element_text(colour = "#24313B", size = 8.7),
        legend.position  = "top",
        legend.text      = element_text(colour = "#24313B", size = 9, margin = margin(l = 4, r = 22)),
        legend.key.width = unit(28, "pt"),
        plot.margin      = margin(2, 82, 4, 4))

# ---- 5.5 Save the figure ----
width_3  <- 16 / 2.54    # 16 cm, in inches
height_3 <- 290 / 72

ggsave("paper/figures/Figure3-A.png", figure_3, device = ragg::agg_png, width = width_3, height = height_3, dpi = 400, bg = "white")

# The manuscript uses the PDF. quartz() embeds Arial on a Mac, cairo_pdf() is for other systems.
if (capabilities("aqua")) {
  quartz(file = "paper/figures/Figure3-A.pdf", type = "pdf", width = width_3, height = height_3)
} else {
  cairo_pdf("paper/figures/Figure3-A.pdf", width = width_3, height = height_3)
}
print(figure_3)
invisible(dev.off())

message("02_descriptives.R done.")
