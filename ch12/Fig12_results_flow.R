# ==============================================================================
# Chapter 12: Results version of the simulation workflow (Fig. 12.1)
# Higher Education Policy Analysis Using Quantitative Techniques (2nd Edition)
# Source: https://github.com/higher-ed-policy-analysis-2nd-edition/code/tree/main/ch12
# Author: Marvin A. Titus
# Date: December 2026
# NOTE: Code development was assisted by Claude (Anthropic). The author
#       provided specifications and reviewed, tested, and validated all code.
# ==============================================================================
#
# Overview:
#   Draws the simulation workflow of Fig. 12.1 with the chapter's results in
#   each box: data, selection equation, MTE curve, exposure, displacement,
#   PRTE, CBA accounts, priors, posterior draws, posterior summary, and the
#   sensitivity check. Every number is computed here, so the figure updates
#   whenever the results change.
#
#   Point estimates are recomputed from Example_12_1.dta. They involve no
#   random draws, so they match Stata_code12.do and R_code12.R exactly.
#   Posterior summaries are read from sim_results_ch12.dta, the file of
#   posterior draws saved in Section 8 of Stata_code12.do or R_code12.R.
#
#   NOTE: Both chapter scripts save their draws to the same file name,
#   Output/tables/sim_results_ch12.dta, so this figure uses whichever script
#   ran last. Because Stata and R use different random-number generators,
#   the posterior numbers differ slightly between the two. To reproduce the
#   numbers reported in the chapter, run Stata_code12.do last.
#
# Requirements:
#   R 4.3 or later; haven, ggplot2, sandwich, car
#   Run R_code12.R or Stata_code12.do first (for sim_results_ch12.dta).
#
# Output:
#   Output/graphs/fig12_results_flow_R.png
#   The ggplot object `fig12_flow` is left in memory, so the Chapter 13 deck
#   can reuse it (e.g., rvg::dml(ggobj = fig12_flow)).
# ==============================================================================


# ------------------------------------------------------------------------------
# Section 1: Setup
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(haven)     # read_dta()
  library(ggplot2)   # drawing
  library(sandwich)  # vcovHC()           - robust first-stage F
  library(car)       # linearHypothesis() - robust first-stage F
})

# ── Working directory and paths (same logic as R_code12.R) ──────────────────
user <- Sys.info()[["user"]]
if (user == "marvi") {
  base_dir <- "C:/Users/marvi/Dropbox/Book/2nd Edition/Chapter 12"
} else {
  base_dir <- "."
}
setwd(base_dir)
graphs_dir <- "Output/graphs"
tables_dir <- "Output/tables"
dir.create(graphs_dir, showWarnings = FALSE, recursive = TRUE)

data_file <- "Example_12_1.dta"
data_url  <- "https://raw.githubusercontent.com/higher-ed-policy-analysis-2nd-edition/data/main/ch12/Example_12_1.dta"
sim_file  <- file.path(tables_dir, "sim_results_ch12.dta")

# ── Parameters (must match Section 1 of R_code12.R and Stata_code12.do) ─────
X_controls <- c("female", "black", "hispanic", "asian", "age_ba", "firstgen",
                "parent_income_q", "parent_grad", "ugpa", "stem_major",
                "bus_major", "ed_major", "selective_inst", "public_ug",
                "state_unemp", "metro")
discount_rate   <- 0.03
career_years    <- 30
subsidy_rate    <- 0.20
tax_rate        <- 0.20
cap_threshold   <- 100      # $000s
prior_sd_salary  <- 0.10
prior_hw_subsidy <- 0.05
prior_sd_tuition <- 0.08
tax_lo <- 0.15
tax_hi <- 0.25

# ── Figure size ──────────────────────────────────────────────────────────────
# The layout is drawn on a 1,100 x 860 grid and scaled to fig_width_in.
# All text and line sizes scale with it.
fig_width_in <- 6.5
fig_dpi      <- 600


# ------------------------------------------------------------------------------
# Section 2: Point estimates (recomputed from Example_12_1.dta)
# ------------------------------------------------------------------------------

if (!file.exists(data_file)) {
  download.file(data_url, data_file, mode = "wb", quiet = TRUE)
}
dat <- haven::read_dta(data_file)

rhs <- function(y, x) as.formula(paste(y, "~", paste(x, collapse = " + ")))

# Base salary: geometric mean salary of non-completers
base_salary <- round(exp(mean(dat$ln_salary[dat$masters == 0])))

# Exposure
dat$above_cap    <- as.numeric(dat$grad_plus_loans > cap_threshold)
dat$loan_overage <- pmax(0, dat$grad_plus_loans - cap_threshold)
n_all     <- nrow(dat)
n_comp    <- sum(dat$masters == 1)
n_noncomp <- sum(dat$masters == 0)
n_exp_c   <- sum(dat$masters == 1 & dat$above_cap == 1)
n_exp_nc  <- sum(dat$masters == 0 & dat$above_cap == 1)

# First stage: robust F on the instrument (linear probability model)
lpm <- lm(rhs("masters", c("ga_funding_adj", X_controls)), data = dat)
f_first <- linearHypothesis(lpm, "ga_funding_adj = 0",
                            vcov. = vcovHC(lpm, type = "HC1"), test = "F")[2, "F"]

# Probit selection equation (Eq. 12.1) and propensity score
probit <- glm(rhs("masters", c("ga_funding_adj", X_controls)),
              data = dat, family = binomial(link = "probit"))
dat$phat  <- predict(probit, type = "response")
dat$phat2 <- dat$phat^2
phat_comp <- mean(dat$phat[dat$masters == 1])
phat_exp  <- mean(dat$phat[dat$masters == 1 & dat$above_cap == 1])

# MTE regression (Eq. 12.2) and MTE coefficients (Eq. 12.3)
mte_fit <- lm(rhs("ln_salary", c("masters", "masters:phat", "masters:phat2",
                                 X_controls, "phat", "phat2")), data = dat)
cf <- coef(mte_fit)
m0 <- unname(cf["masters"] + cf["phat"])
m1 <- unname(2 * (cf["masters:phat"] + cf["phat2"]))
m2 <- unname(3 * cf["masters:phat2"])

# Treatment parameters (Chapter 11, Eq. 11.3 weights)
I_fun <- function(p) m0*p + m1*p^2/2 + m2*p^3/3
ate <- m0 + m1/2 + m2/3
I_i <- I_fun(dat$phat)
att <- sum(I_i) / sum(dat$phat)
atu <- (n_all * ate - sum(I_i)) / (n_all - sum(dat$phat))
dat$tt_hat <- I_i / dat$phat

# Displacement and PRTE
dat$p_disp <- pnorm(dat$loan_overage / 50) * dat$above_cap
dat$disp_E <- dat$p_disp * dat$masters
comp <- dat$masters == 1
exp_c <- comp & dat$above_cap == 1
n_disp   <- sum(dat$disp_E[comp])
pi_mean  <- mean(dat$p_disp[exp_c])
pi_range <- range(dat$p_disp[exp_c])
prte     <- sum(dat$disp_E[comp] * dat$tt_hat[comp]) / n_disp

# Point-estimate CBA by account ($000s; Section 6 of the chapter scripts)
pv <- function(yrs) (1 - (1 + discount_rate)^(-yrs)) / discount_rate
cba <- function(pd, yrs) {
  de <- pd * dat$masters
  bc <- sum((de * pmax(0, exp(dat$tt_hat) - 1) * (base_salary/1000) * pv(yrs))[comp])
  eg <- sum((de * pmax(0, 1 - exp(dat$tt_hat)) * (base_salary/1000) * pv(yrs))[comp])
  at <- sum(de * dat$gross_tuition)
  ld <- sum(de * dat$grad_plus_loans)
  sc <- sum(subsidy_rate * (dat$above_cap - de) * dat$loan_overage)
  fs <- sum(subsidy_rate * (de * dat$grad_plus_loans +
                            (dat$above_cap - de) * dat$loan_overage))
  ir <- sum((de * dat$net_inst_rev)[comp])
  stu <- -(1 - tax_rate) * (bc - eg) + at + (1 - subsidy_rate) * ld - ld - sc
  fed <- fs - tax_rate * (bc - eg)
  ins <- -ir
  c(students = stu, federal = fed, institutions = ins, nb = stu + fed + ins)
}
acct <- cba(dat$p_disp, career_years)

pd_alt <- (2 * pnorm(dat$loan_overage / 50) - 1) * dat$above_cap
sens <- c(base_30 = cba(dat$p_disp, 30)[["nb"]], base_10 = cba(dat$p_disp, 10)[["nb"]],
          alt_30  = cba(pd_alt, 30)[["nb"]],     alt_10  = cba(pd_alt, 10)[["nb"]])


# ------------------------------------------------------------------------------
# Section 3: Posterior summaries (read from sim_results_ch12.dta)
# ------------------------------------------------------------------------------

if (!file.exists(sim_file)) {
  stop("Posterior draws not found: ", sim_file,
       "\nRun R_code12.R or Stata_code12.do first.")
}
sim <- haven::read_dta(sim_file)
n_draws <- nrow(sim)
nb_post_mean <- mean(sim$net_benefit_s)
nb_post_ci   <- unname(quantile(sim$net_benefit_s, c(0.025, 0.975), type = 2))  # type 2 = Stata _pctile
p_nb_pos     <- mean(sim$net_benefit_s > 0)
p_prte_att   <- mean(sim$prte_s > sim$att_s)
sim_date     <- sub(" 0", " ", format(file.mtime(sim_file), "%B %d, %Y"))

cat("\n--- Values shown in the figure ---\n")
cat(sprintf("Displaced: %.1f   PRTE: %.4f   ATT: %.4f\n", n_disp, prte, att))
cat(sprintf("Accounts ($000s): students %.1f, federal %.1f, institutions %.1f, NB %.1f\n",
            acct[["students"]], acct[["federal"]], acct[["institutions"]], acct[["nb"]]))
cat(sprintf("Posterior NB: mean %.1f, 95%% CrI [%.1f, %.1f], P(NB>0) = %.3f, P(PRTE>ATT) = %.3f\n",
            nb_post_mean, nb_post_ci[1], nb_post_ci[2], p_nb_pos, p_prte_att))


# ------------------------------------------------------------------------------
# Section 4: Text formatting helpers
# ------------------------------------------------------------------------------

MINUS <- "\u2212"
num <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")
sgn <- function(x, d = 3) paste0(ifelse(x < 0, MINUS, ""), num(abs(x), d))
mil <- function(x) paste0(ifelse(x < 0, MINUS, ""), "$", num(abs(x) / 1000, 1), "M")
pct <- function(logpts) paste0("\u2248 ", round(100 * (exp(logpts) - 1)), "%")
pm  <- function(x) paste0(ifelse(x < 0, paste0(" ", MINUS, " "), " + "), num(abs(x), 3))
# Plotmath-safe quoting for labels drawn with parse = TRUE
q <- function(s) paste0('"', gsub('"', '\\\\"', s), '"')


# ------------------------------------------------------------------------------
# Section 5: Draw the figure
# ------------------------------------------------------------------------------
# Layout units: 1,100 wide x 860 tall, y measured downward from the top
# (as in the SVG version). k converts layout units to the final size.

k  <- fig_width_in / 11                      # 1 layout unit = k/100 inch
sz <- function(px) px * 0.72 * k / ggplot2::.pt   # text size (px -> mm)
lw <- function(px) px * 0.75 * k / ggplot2::.pt * 2.13  # line width
FAM <- "sans"

g <- ggplot() +
  scale_x_continuous(limits = c(0, 1100), expand = c(0, 0)) +
  scale_y_reverse(limits = c(860, 0), expand = c(0, 0)) +
  coord_fixed() +
  theme_void() +
  theme(plot.background = element_rect(fill = "white", colour = NA))

band <- function(g, y, h, title, title_w, question) {
  g +
    annotate("rect", xmin = 20, xmax = 1080, ymin = y, ymax = y + h,
             fill = "grey95", colour = "grey60", linewidth = lw(1)) +
    annotate("text", x = 36, y = y + 26, label = title, hjust = 0,
             size = sz(16), fontface = "bold", family = FAM) +
    annotate("text", x = 36 + title_w, y = y + 26, label = question, hjust = 0,
             size = sz(14), fontface = "italic", colour = "grey20", family = FAM)
}

# lines: character vector; bold: indices of bold lines; parse: indices drawn
# with plotmath (label must already be a plotmath expression)
box <- function(g, x, y, w, h, title, lines, ys, bold = integer(0),
                parse = integer(0)) {
  g <- g +
    annotate("rect", xmin = x, xmax = x + w, ymin = y, ymax = y + h,
             fill = "white", colour = "black", linewidth = lw(1.5)) +
    annotate("text", x = x + w/2, y = y + 24, label = title,
             size = sz(15), fontface = "bold", family = FAM)
  for (i in seq_along(lines)) {
    g <- g + annotate("text", x = x + 14, y = ys[i], label = lines[i], hjust = 0,
                      size = sz(13.5), family = FAM, parse = i %in% parse,
                      fontface = if (i %in% bold) "bold" else "plain")
  }
  g
}

arrow_head <- grid::arrow(length = grid::unit(7 * k / 6.5 * 1.1, "mm"),
                          type = "closed")
seg <- function(g, x, y, xend, yend, dashed = FALSE) {
  g + annotate("segment", x = x, y = y, xend = xend, yend = yend,
               linewidth = lw(1.8), arrow = arrow_head,
               linetype = if (dashed) "dashed" else "solid")
}
path <- function(g, xs, ys, dashed = FALSE) {   # elbow connector, arrow at end
  n <- length(xs)
  lt <- if (dashed) "dashed" else "solid"
  for (i in seq_len(n - 2)) {      # plain segments (passing arrow = NULL to
    g <- g + annotate("segment",   # annotate() drops the layer in ggplot2 3.4)
                      x = xs[i], y = ys[i], xend = xs[i+1], yend = ys[i+1],
                      linewidth = lw(1.8), linetype = lt)
  }
  seg(g, xs[n-1], ys[n-1], xs[n], ys[n], dashed = dashed)   # last one has the arrow
}

# ── Section 1 band: Estimate returns ────────────────────────────────────────
g <- band(g, 20, 215, "1. Estimate returns", 164,
          "What is a master's degree worth, and to whom?")
g <- box(g, 40, 62, 300, 155, "Data",
         c(paste0("N = ", num(n_all), " students (synthetic, B&B-based)"),
           paste0(num(n_comp), " completers (", num(100 * n_comp / n_all, 1), "%)"),
           paste0(num(n_noncomp), " non-completers"),
           paste0("Base salary, no master's: $", num(base_salary))),
         ys = c(114, 138, 162, 186))
g <- box(g, 400, 62, 300, 155, "Selection equation (Eq. 12.1)",
         c(paste0(q("Probit"), " %->% ", q("propensity score, "), "*hat(p)"),
           paste0(q("Mean "), "*hat(p)*", q(paste0(", all completers: ", num(phat_comp, 3)))),
           paste0(q("Mean "), "*hat(p)*", q(paste0(", exposed completers: ", num(phat_exp, 3)))),
           paste0("First-stage F (GA funding) = ", num(f_first))),
         ys = c(114, 138, 162, 186), parse = 1:3)
g <- box(g, 760, 62, 300, 155, "MTE curve (Eq. 12.3)",
         c(paste0("MTE(u) = ", num(m0, 3), pm(m1), "u", pm(m2), "u\u00b2"),
           paste0("ATE = ", num(ate, 3), " (", pct(ate), ")"),
           paste0("ATT = ", num(att, 3), " (", pct(att), ")"),
           paste0("ATU = ", num(atu, 3), " (", pct(atu), ")")),
         ys = c(114, 138, 162, 186))
g <- seg(g, 340, 140, 398, 140)
g <- seg(g, 700, 140, 758, 140)

# ── Section 2 band: Simulate the policy ─────────────────────────────────────
g <- band(g, 255, 235, "2. Simulate the policy", 204,
          "What happens under the $100,000 limit, and who bears the cost?")
g <- box(g, 40, 297, 235, 175, "Exposure",
         c(paste0(num(n_exp_c), " completers borrow"),
           "more than $100,000",
           paste0("(", num(100 * n_exp_c / n_comp, 1), "% of completers)"),
           paste0(num(n_exp_nc), " non-completers"),
           "above the limit"),
         ys = c(348, 368, 388, 416, 436))
g <- box(g, 305, 297, 235, 175, "Displacement",
         c("\u03c0 = \u03a6(overage / 50)",
           paste0("Mean \u03c0 = ", num(pi_mean, 2)),
           paste0("(range ", num(pi_range[1], 2), " to ", num(pi_range[2], 2), ")"),
           "Expected displaced:",
           paste0(num(n_disp, 1), " students")),
         ys = c(348, 372, 396, 424, 446), bold = 5)
g <- box(g, 570, 297, 235, 175, "PRTE",
         c("Return lost by",
           "displaced completers:",
           paste0("PRTE = ", num(prte, 3), " (", pct(prte), ")"),
           "vs. all completers:",
           paste0("ATT = ", num(att, 3), " (", pct(att), ")")),
         ys = c(348, 368, 396, 424, 446), bold = 3)
# CBA accounts: labels left, amounts right-aligned
g <- g +
  annotate("rect", xmin = 835, xmax = 1060, ymin = 297, ymax = 472,
           fill = "white", colour = "black", linewidth = lw(1.5)) +
  annotate("text", x = 947.5, y = 321, label = "CBA accounts",
           size = sz(15), fontface = "bold", family = FAM) +
  annotate("text", x = 849, y = c(348, 372, 396), hjust = 0, size = sz(13.5),
           family = FAM, label = c("Students", "Federal government", "Institutions")) +
  annotate("text", x = 1046, y = c(348, 372, 396), hjust = 1, size = sz(13.5),
           family = FAM, label = c(mil(acct[["students"]]), mil(acct[["federal"]]),
                                   mil(acct[["institutions"]]))) +
  annotate("segment", x = 849, xend = 1046, y = 408, yend = 408, linewidth = lw(1)) +
  annotate("text", x = 849, y = 430, hjust = 0, size = sz(13.5), fontface = "bold",
           family = FAM, label = "Net social benefit") +
  annotate("text", x = 1046, y = 452, hjust = 1, size = sz(13.5), fontface = "bold",
           family = FAM, label = mil(acct[["nb"]]))
g <- seg(g, 275, 384, 303, 384)
g <- seg(g, 540, 384, 568, 384)
g <- seg(g, 805, 384, 833, 384)
g <- seg(g, 222, 217, 222, 295)                                   # Data -> Exposure
g <- path(g, c(910, 910, 687.5, 687.5), c(217, 240, 240, 295))    # MTE -> PRTE

# ── Section 3 band: Quantify uncertainty ────────────────────────────────────
g <- band(g, 530, 210, "3. Quantify uncertainty", 196,
          "How confident can we be in the answer?")
g <- box(g, 40, 572, 300, 150, "Priors (Table 12.2)",
         c(paste0("Base salary: log-normal, SD ", num(prior_sd_salary, 2)),
           paste0("Subsidy rate: uniform, ", num(100 * (subsidy_rate - prior_hw_subsidy)),
                  "\u2013", num(100 * (subsidy_rate + prior_hw_subsidy)), "%"),
           paste0("Tax rate: uniform, ", num(100 * tax_lo), "\u2013", num(100 * tax_hi), "%"),
           paste0("Tuition: log-normal multiplier, SD ", num(prior_sd_tuition, 2))),
         ys = c(624, 648, 672, 696))
g <- box(g, 400, 572, 300, 150, "Draw parameters",
         c("One draw of MTE coefficients",
           "(m0, m1, m2) + one draw of each prior",
           "Recompute PRTE and CBA",
           paste0("Repeat ", num(n_draws), " times")),
         ys = c(624, 648, 676, 700), bold = 4)
g <- box(g, 760, 572, 300, 150, "Summarize (Table 12.3)",
         c(paste0("Net social benefit: mean ", mil(nb_post_mean)),
           paste0("95% CrI: ", mil(nb_post_ci[1]), " to ", mil(nb_post_ci[2])),
           paste0("P(NB > 0) = ", num(p_nb_pos, 3)),
           paste0("P(PRTE > ATT) = ", num(p_prte_att, 3))),
         ys = c(624, 648, 676, 700), bold = 3:4)
g <- seg(g, 340, 647, 398, 647)
g <- seg(g, 700, 647, 758, 647)
# Dashed loop: each draw re-enters PRTE and CBA, then returns
g <- seg(g, 610, 572, 610, 474, dashed = TRUE)
g <- path(g, c(947.5, 947.5, 680, 680), c(472, 506, 506, 570), dashed = TRUE)
g <- g + annotate("text", x = 696, y = 524, hjust = 0, size = sz(12.5),
                  fontface = "italic", family = FAM,
                  label = paste0("each of the ", num(n_draws),
                                 " draws re-enters PRTE and CBA"))

# ── Sensitivity strip ───────────────────────────────────────────────────────
all_neg <- all(sens < 0)
g <- g +
  annotate("rect", xmin = 20, xmax = 1080, ymin = 758, ymax = 816,
           fill = "white", colour = "black", linewidth = lw(1), linetype = "dotted") +
  annotate("text", x = 36, y = 780, hjust = 0, size = sz(14), fontface = "bold",
           family = FAM, label = "Sensitivity (Sect. 12.7.3), net social benefit:") +
  annotate("text", x = 36, y = 804, hjust = 0, size = sz(13.5), family = FAM,
           label = paste0("\u03a6(overage/50): ", mil(sens[["base_30"]]), " (30 yrs), ",
                          mil(sens[["base_10"]]), " (10 yrs)")) +
  annotate("text", x = 400, y = 804, hjust = 0, size = sz(13.5), family = FAM,
           label = paste0("2\u03a6(overage/50) ", MINUS, " 1: ", mil(sens[["alt_30"]]),
                          " (30 yrs), ", mil(sens[["alt_10"]]), " (10 yrs)")) +
  annotate("text", x = 1064, y = 804, hjust = 1, size = sz(13.5), family = FAM,
           fontface = "italic",
           label = if (all_neg) "Negative in all four scenarios"
                   else "Sign differs across scenarios")

# ── Notes ───────────────────────────────────────────────────────────────────
g <- g +
  annotate("text", x = 20, y = 835, hjust = 0, size = sz(11.5), colour = "grey20",
           family = FAM, parse = TRUE,
           label = paste0(q("Note: Point estimates unless labeled as posterior. Dollar amounts are present values (3% discount rate). Log-point returns converted as "),
                          "*e^x*", q(" - 1. CrI = credible interval."))) +
  annotate("text", x = 20, y = 851, hjust = 0, size = sz(11.5), colour = "grey20",
           family = FAM,
           label = paste0("Source: Example_12_1.dta; posterior draws from sim_results_ch12.dta (",
                          sim_date, ")."))

fig12_flow <- g


# ------------------------------------------------------------------------------
# Section 6: Save
# ------------------------------------------------------------------------------

out_png <- file.path(graphs_dir, "fig12_results_flow_R.png")
ggsave(out_png, plot = fig12_flow, width = fig_width_in,
       height = fig_width_in * 860 / 1100, dpi = fig_dpi, bg = "white")
cat("Figure written to", out_png, "\n")
if (interactive()) print(fig12_flow)
