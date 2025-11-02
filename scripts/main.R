
# - racial resentment ---------------------------------------------- #
# - 02 | analyses -------------------------------------------------- #

### note: this script
###       (a) collects & cleans the ANES 2016-2020 panel data,
###       (b) appends the newly released 2024 panel component.

rm(list = ls()) # clean-up

pacman::p_load(
  ggfixest,
  fixest,
  hrbrthemes,
  tidyverse)

# --- helpers
my_oka <-
  c("#608B4C",
    "#F4D448",
    "#084B99",
    "#820600")
theme_set(theme_ipsum_rc(
  grid = "XY",
  axis_title_size = 12
))
`%nin%` = Negate(`%in%`)

# --- datafile
d <- readRDS("data/output/d.rds")

# ------------------------------------------------------------------ #
# PART 1: PLOT ----------------------------------------------------- #
# ------------------------------------------------------------------ #

# --- all sample (including non-voters)
d |>
  mutate(year = factor(year)) |>
  select(id, year, resent, sample) |>
  ggplot(aes(x = resent, 
             y = sample, 
             col = year)) +
  geom_smooth(se = T,
              linewidth = 0.5,
              fill = "grey95") +
  labs(
    x = 
      '"Racial Resentment" Scale',
    y = 
      'Probability of Voting for Trump',
    title = 
      '"Racial Resentment" and Voting for Trump',
    subtitle = 
      "Non-Hispanic Whites in ANES 2016-2024 Panel (N = 1,530)",
    caption = 
      "tkeskinturk.github.io",
    col = ""
  ) +
  theme(legend.position = "top") +
  scale_color_manual(values = my_oka[1:3]) +
  scale_y_continuous(breaks = c(0.0,
                                0.2,
                                0.4,
                                0.6,
                                0.8))
ggsave(
  "output/figure_1.png",
  width = 8,
  height = 6,
  units = "in",
  dpi = 500,
  bg = "white"
)

# --- replicate among voters
d |>
  filter(is.na(voters) == FALSE) |> 
  mutate(year = factor(year)) |>
  select(id, year, resent, voters) |>
  ggplot(aes(x = resent, 
             y = voters, 
             col = year)) +
  geom_smooth(se = T,
              linewidth = 0.5,
              fill = "grey95") +
  labs(
    x = 
      '"Racial Resentment" Scale',
    y = 
      'Probability of Voting for Trump',
    title = 
      '"Racial Resentment" and Voting for Trump',
    subtitle = 
      "Non-Hispanic Whites in ANES 2016-2024 Panel (N = 1,331)",
    caption = 
      "tkeskinturk.github.io",
    col = ""
  ) +
  theme(legend.position = "top") +
  scale_color_manual(values = my_oka[1:3])

# ------------------------------------------------------------------ #
# PART 2: CHANGE VARIATION ----------------------------------------- #
# ------------------------------------------------------------------ #

# --- some important values
y <- d$resent - mean(d$resent)
r <- lm(resent ~ factor(id) + factor(year),
        data = d)$residuals ## residuals

# --- plot
ggplot() +
  ## observed distribution
  geom_density(
    data = tibble(c = y),
    aes(x = c),
    bw = 0.01,
    linetype = "dashed",
    linewidth = 0.25
  ) +
  ## distribution after fixed effects
  geom_density(
    data = tibble(r = r),
    aes(x = r),
    bw = 0.01,
    linetype = "solid",
    linewidth = 0.5,
    color = my_oka[4]
  ) +
  ## label and reorganize
  coord_cartesian(ylim = c(0, 5)) +
  labs(
    title =
      "Racial Resentment Distribution",
    subtitle =
      "Original distribution in dark. Distribution after fixed effects in red.",
    x =
      "Racial Resentment Scale (Centered on Zero)",
    y =
      "Density",
    caption =
      "tkeskinturk.github.io"
  ) +
  scale_x_continuous(limits = c(-0.7, 0.7), breaks = round(seq(
    from = -0.6, to = 0.6, by = 0.2
  ), 2))
ggsave(
  "output/figure_2.png",
  width = 8,
  height = 5,
  units = "in",
  dpi = 500,
  bg = "white"
)

# ------------------------------------------------------------------ #
# PART 3: MODELING CHANGE ------------------------------------------ #
# ------------------------------------------------------------------ #

# --- model

# all sample
m1 <- feols(
  sample ~ resent | id + year,
  data = d,
  vcov = "cluster"
)
# all voters
m2 <- feols(
  voters ~ resent | id + year,
  data = d,
  vcov = "cluster"
)

# --- plot
bind_rows(broom::tidy(m1), broom::tidy(m2)) |>
  mutate(model = c("All Sample", "All Voters")) |>
  ggplot(
    aes(
      x = model,
      y = estimate,
      ymin = estimate - 1.96 * std.error,
      ymax = estimate + 1.96 * std.error
    )
  ) +
  scale_y_continuous(limits = c(-0.05, 0.20)) +
  geom_pointrange() +
  theme(legend.position = "none") +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    col = "gray40",
    linewidth = 0.25
  ) +
  labs(
    x =
      "Modeling Sample",
    y =
      "Estimate",
    title =
      "The Effect of Racial Resentment on Vote Choice",
    subtitle =
      "Two-Way Fixed Effects",
    caption =
      "tkeskinturk.github.io"
  )
ggsave(
  "output/figure_3.png",
  width = 8,
  height = 5,
  units = "in",
  dpi = 500,
  bg = "white"
)

# ------------------------------------------------------------------ #
