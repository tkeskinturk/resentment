
# - racial resentment ---------------------------------------------- #
# - 01 | cleaner --------------------------------------------------- #

### note: this script
###       (a) collects & cleans the ANES 2016-2020 panel data,
###       (b) appends the newly released 2024 panel component.

rm(list = ls()) # clean-up

pacman::p_load(
  zoo,
  purrr,
  haven,
  tidyverse)
`%nin%` = Negate(`%in%`)

# ------------------------------------------------------------------ #
# PART 1: 2016-2020 PANEL ------------------------------------------ #
# ------------------------------------------------------------------ #

# --- load
d1 <- read_sav("data/anes-p.sav")

# --- subset
d1 <- d1 |>
  zap_labels() |> 
  select(
    ## original ID
    id = V160001_orig,
    ## 2016~resentment
    V162211,
    V162212,
    V162213,
    V162214,
    ## 2016~votechoice
    vote16 = V162062x,
    ## 2020~resentment
    V202300,
    V202301,
    V202302,
    V202303,
    ## 2020~votechoice
    vote20 = V202110x
  )

# --- resentment
d1 <- d1 |> 
  mutate_at(
    .vars = c("V162211", "V162214", "V202300", "V202303"),
    .funs = ~case_match(
      .,
      1 ~ 1,
      2 ~ 0.75,
      3 ~ 0.50,
      4 ~ 0.25,
      5 ~ 0,
      .default = NA_real_
    )
  ) |> 
  mutate_at(
    .vars = c("V162212", "V162213", "V202301", "V202302"),
    .funs = ~case_match(
      .,
      1 ~ 0,
      2 ~ 0.25,
      3 ~ 0.50,
      4 ~ 0.75,
      5 ~ 1,
      .default = NA_real_
    )
  ) |> 
  mutate(
    resent16 = (V162211 + V162212 + V162213 + V162214) / 4,
    resent20 = (V202300 + V202301 + V202302 + V202303) / 4
  )

# --- votechoice
d1 <- d1 |> 
  mutate(
    voters16 = case_match(
      vote16,
      2 ~ 1,
      c(1, 3, 4, 5) ~ 0,
      .default = NA_real_
      ),
    sample16 = case_match(
      vote16,
      2 ~ 1,
      c(1, 3, 4, 5, -2) ~ 0,
      .default = NA_real_
    ),
    voters20 = case_match(
      vote20,
      2 ~ 1,
      c(1, 3, 4, 5) ~ 0,
      .default = NA_real_
    ),
    sample20 = case_match(
      vote20,
      2 ~ 1,
      c(1, 3, 4, 5, -1) ~ 0,
      .default = NA_real_
    )    
  )

# --- clean-up
d1 <- d1 |> 
  select(id,
         resent16,
         resent20,
         sample16,
         sample20,
         voters16,
         voters20)
  
# ------------------------------------------------------------------ #
# PART 2: 2024 FOLLOW-UP ------------------------------------------- #
# ------------------------------------------------------------------ #

# --- load
d2 <- read_dta("data/anes24.dta")
  
# --- subset
d2 <- d2 |>
  zap_labels() |> 
  ## panel subset
  filter(
    V240003 == 1
  ) |> 
  ## non-Hispanic Whites
  filter(
    V241501x == 1
  ) |> 
  select(
    ## original ID
    id = V160001_orig,
    ## 2024~resentment
    V242300,
    V242301,
    V242302,
    V242303,
    ## 2024~votechoice
    vote24 = V242096x
  )

# --- resentment
d2 <- d2 |> 
  mutate_at(
    .vars = c("V242300", "V242303"),
    .funs = ~case_match(
      .,
      1 ~ 1,
      2 ~ 0.75,
      3 ~ 0.50,
      4 ~ 0.25,
      5 ~ 0,
      .default = NA_real_
    )
  ) |> 
  mutate_at(
    .vars = c("V242301", "V242302"),
    .funs = ~case_match(
      .,
      1 ~ 0,
      2 ~ 0.25,
      3 ~ 0.50,
      4 ~ 0.75,
      5 ~ 1,
      .default = NA_real_
    )
  ) |> 
  mutate(
    resent24 = (V242300 + V242303 + V242301 + V242302) / 4
  )
  
# --- votechoice
d2 <- d2 |> 
  mutate(
    voters24 = case_match(
      vote24,
      2 ~ 1,
      c(1, 3, 4, 5, 6) ~ 0,
      .default = NA_real_
    ),
    sample24 = case_match(
      vote24,
      2 ~ 1,
      c(1, 3, 4, 5, 6, -2) ~ 0,
      .default = NA_real_
    )
  )

# --- clean-up
d2 <- d2 |> 
  select(id,
         resent24,
         sample24,
         voters24)

# ------------------------------------------------------------------ #
# PART 3: MATCH ---------------------------------------------------- #
# ------------------------------------------------------------------ #

# --- match
d <- inner_join(d1, d2, by = "id")
  
# --- drops
d <- d |> 
  select(
    id,
    resent16,
    resent20,
    resent24,
    voters16,
    voters20,
    voters24,
    sample16,
    sample20,
    sample24
  ) |> 
  drop_na(
    c("resent16",
      "resent20",
      "resent24",
      "sample16",
      "sample20",
      "sample24")
  )

# --- pivot
d <- d |> 
  pivot_longer(
    cols = -id,
    names_to = c(".value", "year"),
    names_pattern = "([a-z]+)(\\d+)$"
  ) |> 
  mutate(
    year = as.integer(year) + 2000
  )

saveRDS(d, "data/output/d.rds")

# ------------------------------------------------------------------ #
