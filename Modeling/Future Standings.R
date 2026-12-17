# This is a modest attempt to predict the future standings of the league for the next three years based
# on the expected value added from players on the roster. It is by no means comprehensive and mainly necessary
# for valuing future draft picks.
#
# Each simulation:
#   1. samples a fresh quantile of every rostered player's (and draft pick's) projected value added
#      for the season and sums each team's top 12,
#   2. plays out the season week by week (games already played keep their real result), with
#      weekly points ~ Normal(R + team VA / season weeks, sigma) (see Future Standings Support.R),
#   3. plays the playoffs, and
#   4. uses the final standings to set the next draft's order before moving on to the next season.
#
# future_standings_at() (Future Standings Support.R) runs these simulations for the league as it
# stood on any date. It runs for today (final_standings_odds.csv, used by Pick Values and the app)
# and for each past date with saved rosters and picks (Scraping.R) and player simulations
# (Player Total Value.R), in final_standings_odds_time.csv (the same columns plus the date).
# Today's first season (the season under way, or the next one in the offseason) comes instead
# from first_season_at(), which simulates that season alone ten times as often; it also gives
# this week's games for the Current Matchups page. So every odds for the first season (the app's
# pages, Pick Values, #1 pick odds for the next draft, and today's point over time) come from
# those simulations, and the later seasons from future_standings_at().

suppressPackageStartupMessages(library("here"))

message("begin computing Future Standings...")

source(here("Modeling/Future Standings Support.R"))

# Settings ----------------------------------------------------------------

seed <- 123
n_sims <- 50000
n_years <- 3
n_top <- 12 # players counted per team (starting lineup plus depth for byes, injuries, and trades)
# today's first season: simulations of that season alone. Each of the 64 combinations of
# this week's six results gets about n_sims_first / 64 of them on average (fewer for
# unlikely ones), so the Playoff Machine needs many (about 2 minutes of computing, spread over
# the cores). Past dates keep n_sims for every season.
n_sims_first <- 500000

# past dates: FALSE adds only the dates missing from final_standings_odds_time.csv (normally
# just the latest); TRUE recomputes every date (about 15 seconds each), e.g. after changing
# the model or recomputing the player simulations. The points model itself has nothing to
# retrain: it is two averages over the games played, fit every run in a fraction of a second.
recompute_standings_time <- getOption("fantasy.recompute_standings_time", FALSE)

set.seed(seed)

# Load Data ---------------------------------------------------------------

player_simulations <- readRDS(here("Modeling/models/player_simulations.rds"))

current_roster <- read_csv(
  here("Data/derived/current_roster.csv"),
  col_types = cols(player_id = "c", roster_id = "i", .default = "c")
) |>
  select(player_id, roster_id)

future_draft_picks <- read_csv(
  here("Data/derived/future_draft_picks.csv"),
  show_col_types = FALSE
)

# Elo ratings (Matchups.R) and the weight on this model in this week's win probability: an
# even split for now. Win Probability Blend.R fits w (win_prob_blend.csv), but with only
# two seasons of games the fit isn't stable yet
weekly_elo <- read_csv(here("Shiny/Saved Files/weekly_elo.csv"), show_col_types = FALSE)
blend_w <- 0.5

# Points Model -------------------------------------------------------------
# fit on every game played so far and used for every date, with the other inputs shared
# by every date

league <- standings_league(as.numeric(names(player_simulations))[1])
fmt <- league$fmt
report_points_model(league$model, league$matchups_table, league$va, fmt, n_top)

plan(multisession, workers = max(1, parallelly::availableCores(omit = 1)))

# Today --------------------------------------------------------------------
# the next n_years seasons from future_standings_at(), with the first season replaced by
# first_season_at()'s (the later seasons still follow each simulation's first season, for
# its draft order). This week's games are won at the blended chance shown in the app (w *
# this model + (1 - w) * Elo): the first season's simulations are reweighted to match
# (scenario_weights(), over the games that count; in the playoffs the others change no
# standing), so its odds follow; later weeks use this model alone, since Elo isn't known
# for them.

today_state <- list(roster = current_roster, picks = future_draft_picks)

message("begin ", n_sims, " future standings simulations...")

all_seasons <- future_standings_at(
  today(),
  today_state,
  player_simulations,
  league,
  n_sims = n_sims,
  seed = seed,
  n_years = n_years,
  n_top = n_top
)

message("begin ", n_sims_first, " simulations of the first season...")

first_counts <- first_season_at(
  today(),
  today_state,
  player_simulations,
  league,
  n_sims = n_sims_first,
  seed = seed,
  n_top = n_top
)

this_week <- NULL
weights <- NULL
if (!is.null(first_counts$games)) {
  this_week <- blend_games(first_counts$games, weekly_elo, blend_w)
  weights <- scenario_weights(first_counts, this_week$blend_a_win[this_week$counts])
}
first_season <- first_season_results(first_counts, weights)

final_standings_odds <- bind_rows(
  first_season$standings,
  all_seasons |> filter(season != first_counts$season)
)

write_csv(final_standings_odds, here("Data/model_output/final_standings_odds.csv"))

# This week -----------------------------------------------------------------
# the week being played, regular season or playoffs, and how the first season finishes
# after each combination of its results that count (see first_season_at()). Written empty
# when no week is left (after the championship and in the offseason), and the Current
# Matchups page says so.
#   week_games.csv      season, week, game, a, b (roster_ids), counts, round, round_order
#                       (this_week_games()), and the chance team a wins: model_a_win (this
#                       model), elo_a_win, a_win (the blend shown)
#   week_scenarios.csv  scenario, roster_id, finish, n (simulations), weight (the
#                       scenario's, so the weighted simulations follow a_win)

week_games <- if (is.null(this_week)) {
  tibble(
    season = double(), week = double(), game = integer(), a = integer(), b = integer(),
    counts = logical(), round = character(), round_order = double(),
    model_a_win = double(), elo_a_win = double(), a_win = double()
  )
} else {
  this_week |>
    transmute(
      season, week, game, a, b, counts, round, round_order,
      model_a_win, elo_a_win, a_win = blend_a_win
    )
}
write_csv(week_games, here("Data/model_output/week_games.csv"))
write_csv(
  first_season$scenarios %||%
    tibble(
      scenario = integer(), roster_id = integer(), finish = integer(), n = integer(),
      weight = double()
    ),
  here("Data/model_output/week_scenarios.csv")
)

# the predictions as made before kickoff, for Win Probability Blend.R (a run on or after
# the week's first game day leaves them as they were)
before_kickoff <- nrow(week_games) > 0 &&
  today() < week_kickoff(league$season_dates, week_games$season[1], week_games$week[1])
if (before_kickoff) {
  live_path <- here("Data/model_output/win_prob_live.csv")
  live <- if (file.exists(live_path)) {
    read_csv(live_path, col_types = cols(date = col_date(), .default = col_double()))
  } else {
    tibble(
      season = double(), week = double(), a = double(), b = double(),
      model_a_win = double(), elo_a_win = double(), date = as_date(character())
    )
  }
  live |>
    filter(!(season == week_games$season[1] & week == week_games$week[1])) |>
    bind_rows(week_games |> transmute(season, week, a, b, model_a_win, elo_a_win, date = today())) |>
    arrange(season, week, a) |>
    write_csv(live_path)
}

# Over Time ----------------------------------------------------------------
# every date with both its rosters and picks and its player simulations. Saved dates are
# kept unless recompute_standings_time is TRUE (today's is always redone), and dropped once
# Scraping.R and Player Total Value.R thin theirs (every date of the last 30 days and one a
# week before that).

rosters_time <- read_csv(
  here("Data/derived/rosters_time.csv"),
  col_types = cols(date = col_date(), player_id = col_character(), .default = col_integer())
)
picks_time <- read_csv(
  here("Data/derived/picks_time.csv"),
  col_types = cols(date = col_date(), season = col_double(), .default = col_integer())
)

simulations_dir <- here("Modeling/models/simulations")
simulation_dates <- list.files(simulations_dir, pattern = "^\\d{4}-\\d{2}-\\d{2}\\.rds$") |>
  str_remove("\\.rds$") |>
  ymd()

roster_dates <- sort(unique(rosters_time$date))
dates <- roster_dates[roster_dates %in% simulation_dates]
if (length(dates) < length(roster_dates)) {
  message(
    length(roster_dates) - length(dates), " date(s) have rosters but no saved player ",
    "simulations (run Player Total Value.R with fantasy.recompute_future_value_time = TRUE)"
  )
}

odds_time_path <- here("Data/model_output/final_standings_odds_time.csv")
standings_time <- if (!recompute_standings_time && file.exists(odds_time_path)) {
  read_csv(odds_time_path, show_col_types = FALSE) |>
    filter(date != today())
} else {
  NULL
}
new_dates <- dates[!dates %in% standings_time$date]

for (i in seq_along(new_dates)) {
  date <- new_dates[i]
  message("standings on ", date, " (", i, " of ", length(new_dates), ")")

  odds <- if (date == today()) {
    final_standings_odds # today's run above (its first season from first_season_at())
  } else {
    future_standings_at(
      date,
      list(
        roster = rosters_time |> filter(date == !!date) |> select(player_id, roster_id),
        picks = picks_time |> filter(date == !!date) |> select(-date)
      ),
      readRDS(file.path(simulations_dir, str_c(date, ".rds"))),
      league,
      n_sims = n_sims,
      seed = seed,
      n_years = n_years,
      n_top = n_top
    )
  }

  standings_time <- bind_rows(standings_time, mutate(odds, date = date, .before = 1))
}

plan(sequential)

if (!is.null(standings_time)) {
  standings_time |>
    filter(date %in% dates) |>
    arrange(date, season, type, roster_id, result) |>
    write_csv(odds_time_path)
}
