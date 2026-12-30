# Grades Support

# libraries
# gt and gtExtras are used only by the shiny = FALSE (interactive) branches, so they are
# called with gt:: / gtExtras:: and load only when needed, not at app start
suppressPackageStartupMessages({
  library("tidyverse")
  theme_set(theme_minimal())
  library("janitor")
  library("plotly")
})

# All Scripts --------------------------------------------------------------
# function to edit tables for shiny
shiny_edit_tables <- function(df) {
  df |>
    mutate(across(where(is.numeric), ~ round(.x, 1))) |>
    rename_with(~ str_replace_all(.x, "_", " "), everything()) |>
    rename_with(~ str_to_title(.x), everything())
}

# player and team names in a table become links: a team name opens Fantasy Teams and a
# player name opens Individual Players (app.R listens for these clicks). A column is
# linked when its values are names; player_choices maps names to player_id (from the app
# data, Workflow/Build App Data.R). Returns the table and which columns were linked.
link_names <- function(df) {
  linked <- character()
  link <- function(class, id, label) {
    escaped <- map_chr(label, \(x) if (is.na(x)) NA_character_ else htmltools::htmlEscape(x))
    case_when(
      is.na(label) ~ NA_character_,
      is.na(id) ~ escaped,
      TRUE ~ str_c(
        "<a href=\"#\" class=\"", class, "\" data-id=\"",
        map_chr(id, \(x) htmltools::htmlEscape(coalesce(x, ""), attribute = TRUE)),
        "\">", escaped, "</a>"
      )
    )
  }
  for (col in names(df)) {
    values <- df[[col]]
    if (!is.character(values) || all(is.na(values))) next
    if (any(values %in% users$display_name)) {
      team_id <- if_else(values %in% users$display_name, values, NA_character_)
      df[[col]] <- link("team-link", team_id, values)
      linked <- c(linked, col)
    } else if (exists("player_choices") && any(values %in% names(player_choices))) {
      player_id <- unname(player_choices[values])
      df[[col]] <- link("player-link", player_id, values)
      linked <- c(linked, col)
    }
  }
  list(df = df, linked = linked)
}

# app tables. A search box and page buttons appear only when the table runs past one
# page; paging = FALSE shows every row with no page buttons; percent names the columns shown with a % sign
# (TRUE for every numeric column); a "Total" row in the first column is bold. Player and
# team names link to their pages (links = FALSE to skip)
dt <- function(
  df,
  page = 5,
  paging = TRUE,
  dom = NULL,
  selection = "none",
  percent = NULL,
  links = TRUE,
  options = list()
) {
  if (is.null(dom)) {
    dom <- if (paging && nrow(df) > page) "ftip" else "t"
  }

  total_row <- nrow(df) > 0 && "Total" %in% df[[1]]
  escape <- TRUE
  if (links && nrow(df) > 0) {
    linked <- link_names(df)
    df <- linked$df
    unlinked <- setdiff(names(df), linked$linked)
    escape <- if (length(unlinked) == 0) FALSE else unlinked
  }

  table <- datatable(
    df,
    rownames = FALSE,
    selection = selection,
    escape = escape,
    class = "compact stripe hover",
    options = modifyList(
      list(
        pageLength = page,
        paging = paging,
        ordering = TRUE,
        scrollX = TRUE,
        dom = dom
      ),
      options
    )
  )

  if (isTRUE(percent)) {
    percent <- names(df)[map_lgl(df, is.numeric)]
  }
  if (length(percent) > 0) {
    table <- table |> formatString(percent, suffix = "%")
  }

  # matched by the first column's value, so the row stays bold on any page or sort
  if (total_row) {
    table <- table |>
      formatStyle(
        names(df)[1],
        target = "row",
        fontWeight = styleEqual("Total", "bold")
      )
  }

  table
}

# a selectable table's row for an id (NULL when it isn't in the table), and the first row
# of the page that shows it (0-based, for DT's displayStart)
row_of <- function(id, ids) {
  row <- match(id, ids)
  if (is.na(row)) NULL else row
}

page_start <- function(id, ids, page = 5) {
  row <- match(id, ids)
  if (is.na(row)) 0 else (row - 1) %/% page * page
}

#position_levels
position_levels <- c("QB", "RB", "WR", "TE", "K", "DST")

# plotly charts in the page's sans-serif font (thematic otherwise leaves them in serif)
font_stack <- "'Source Sans Pro', -apple-system, 'Segoe UI', Roboto, Helvetica, Arial, sans-serif"

as_plotly <- function(p, ...) {
  ggplotly(p + theme(text = element_text(family = font_stack)), ...) |>
    layout(font = list(family = font_stack))
}

# Team colors ---------------------------------------------------------------
# one fixed color per team, assigned in roster_id order, so a team has the same color in
# every chart. Add scale_color_team() or scale_fill_team() to any chart that colors by team
# name. (Twelve colors that pass the dataviz palette checks for neighboring colors; with
# this many, rely on hover or labels as well as color.)
team_palette <- c(
  "#2a78d6", "#eb6834", "#1baf7a", "#eda100", "#e87ba4", "#008300",
  "#6250d6", "#e34948", "#0f8fa8", "#a35f00", "#b53e9a", "#6f9d00"
)

team_colors <- function() {
  teams <- users |> arrange(roster_id)
  set_names(team_palette[seq_len(nrow(teams))], teams$display_name)
}

scale_color_team <- function(...) {
  scale_color_manual(values = team_colors(), ...)
}

scale_fill_team <- function(...) {
  scale_fill_manual(values = team_colors(), ...)
}

# lines for a chart with one line per team (team in the data's team column, the color
# and group mapped to it). With a team to highlight, it is drawn on top in its color and
# a little thicker, and every other team is a thin gray line behind it. Anything that
# isn't a team (the pickers' "none") shows every team in color.
team_lines <- function(data, highlight = NULL) {
  if (is.null(highlight) || !highlight %in% data$team) {
    return(list(geom_line(data = data), scale_color_team()))
  }
  list(
    geom_line(data = filter(data, team != highlight), color = "#d3d2cb", linewidth = .4),
    geom_line(data = filter(data, team == highlight), linewidth = 1),
    scale_color_team()
  )
}

# Individual Players ------------------------------------------------------

# 1st, 2nd, 3rd, ...
ordinal <- function(n) {
  suffix <- case_when(
    n %% 100 %in% 11:13 ~ "th",
    n %% 10 == 1 ~ "st",
    n %% 10 == 2 ~ "nd",
    n %% 10 == 3 ~ "rd",
    TRUE ~ "th"
  )
  str_c(n, suffix)
}

# a player's bio for the Individual Players page, one row per stat (label, value, a detail
# line, and link: where clicking it goes, see tile_links in app.R) in display order, four to a row: position (and fantasy team), experience,
# future value, points per game, then age, games missed, realized value, volatility. Points
# per game, games missed, and volatility are his weekly production (player_production,
# Individual Players.R), each weighted toward recent games.
player_bio <- function(enter_id) {
  info <- basic_info_df |>
    filter(player_id == enter_id) |>
    slice(1)
  production <- player_production |>
    filter(player_id == enter_id)
  team <- assets_df |>
    filter(player_id == enter_id) |>
    pull(display_name) |>
    first(default = NA)
  position_rank <- player_total_value |>
    filter(position == info$position, !is.na(future_value)) |>
    mutate(rank = min_rank(desc(future_value))) |>
    filter(player_id == enter_id) |>
    pull(rank) |>
    first(default = NA)

  sva_cols <- sort(str_subset(names(info), "^total value added \\d{4}$"))
  latest_col <- last(sva_cols)
  realized <- sum(unlist(info[sva_cols]), na.rm = TRUE)

  has_games <- nrow(production) == 1
  positions_label <- str_c(info$position, "s")
  # e.g. "3rd of 138 RBs" (1st is the most points, or the most volatile)
  rank_detail <- function(rank) {
    if (!has_games || is.na(rank)) {
      "too few games to rank"
    } else {
      str_c(ordinal(rank), " of ", production$ranked, " ", positions_label)
    }
  }
  one_decimal <- function(x) if (is.na(x)) "–" else format(round(x, 1), nsmall = 1)

  experience <- info$years_exp + 1 # Sleeper counts the seasons before this one

  tibble(
    label = c(
      "Position",
      "Experience",
      "Future value",
      "Points per game",
      "Age",
      "Games missed",
      "Realized value",
      "Volatility"
    ),
    value = c(
      info$position,
      case_when(
        is.na(experience) ~ "–",
        experience == 1 ~ "1 season",
        .default = str_c(experience, " seasons")
      ),
      scales::comma(info$future_value, accuracy = .1),
      if (has_games) one_decimal(production$points_mean) else "–",
      format(round(info$age, 1), nsmall = 1),
      if (has_games) str_c(round(100 * production$missed_rate), "%") else "–",
      scales::comma(realized, accuracy = .1),
      if (has_games) one_decimal(production$points_sd) else "–"
    ),
    detail = c(
      if (is.na(team)) "not on a roster" else str_c("on ", team),
      "including this season",
      if (is.na(position_rank)) "" else str_c(info$position, position_rank),
      if (has_games) {
        str_c(rank_detail(production$points_rank), ", rolling average")
      } else {
        "no games in the box scores"
      },
      str_c("born ", str_squish(format(info$birth_date, "%B %e, %Y"))),
      if (has_games) {
        str_c(
          production$team_games - production$games, " of ", production$team_games,
          " team games"
        )
      } else {
        ""
      },
      if (is.na(latest_col)) "" else str_c(
        str_extract(latest_col, "\\d{4}$"), ": ",
        scales::comma(coalesce(info[[latest_col]], 0), accuracy = .1)
      ),
      if (has_games) rank_detail(production$sd_rank) else ""
    ),
    # where each tile goes when clicked (tile_links in app.R; NA: no link)
    link = c(
      "player_team",
      NA,
      "player_rankings",
      "player_weekly",
      NA,
      "player_weekly",
      "player_realized",
      "player_weekly"
    )
  )
}

# a player's expected value added by season (the mean used in future value), with 80% and
# 95% credible regions (darker and lighter blue), seasons already played as dots, and a
# dashed line at the first projected season. Hover for the numbers.
plot_future_value <- function(enter_id) {
  first_season <- min(plot_future_value_df$season)
  season_label <- if (exists("upcoming_season_label")) upcoming_season_label else "Current Season"

  df <- plot_future_value_df |>
    filter(player_id == enter_id) |>
    mutate(
      text = str_c(season, "<br>Expected value added: ", round(expected_tva, 1))
    )
  shiny::validate(shiny::need(nrow(df) > 0, "No projections for this player."))

  realized <- season_value_added |>
    filter(player_id == enter_id) |>
    mutate(text = str_c(season, "<br>Value added: ", round(total_value_added, 1)))

  p <- ggplot(df, aes(x = season)) +
    geom_ribbon(aes(ymin = proj_tva_2.5, ymax = proj_tva_97.5), fill = "#cde2fb") +
    geom_ribbon(aes(ymin = proj_tva_10, ymax = proj_tva_90), fill = "#86b6ef") +
    geom_line(aes(y = expected_tva, text = text, group = 1), color = "#104281", linewidth = .8) +
    geom_point(aes(y = expected_tva, text = text), color = "#104281", size = 1.2) +
    geom_point(
      data = realized,
      aes(y = total_value_added, text = text),
      color = "#212529",
      size = 2
    ) +
    scale_x_continuous(breaks = scales::breaks_width(1)) +
    labs(x = "Season", y = "Value added") +
    theme(panel.grid.minor = element_blank())

  as_plotly(p, tooltip = "text") |>
    mark_move(first_season, season_label)
}

tabulate_realized_value <- function(
  va_data,
  enter_id,
  enter_season,
  shiny = FALSE
) {
  player_games <- va_data |>
    filter(player_id == enter_id, season %in% enter_season)
  shiny::validate(shiny::need(
    nrow(player_games) > 0,
    "This player wasn't on a roster in the selected seasons."
  ))
  enter_name <- player_games$name[1]

  df <- player_games |>
    group_by(display_name) |>
    summarize(
      start_week = min(week),
      weeks = n(),
      healthy = sum(sleeper_points > 0),
      starts = sum(type == "starter"),
      `total value added` = sum(value_added),
      # average over the weeks he scored (blank if he never did)
      `mean fantasy points` = if_else(
        healthy > 0,
        sum(sleeper_points) / healthy,
        NA_real_
      )
    ) |>
    arrange(start_week) |>
    select(-start_week)

  if (shiny) {
    df |>
      rename("Team" = display_name) |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538(quiet = TRUE) |>
      gt::fmt_number(
        columns = c(`total value added`, `mean fantasy points`),
        decimals = 2
      ) |>
      gt::cols_label(display_name = "Team") |>
      gt::tab_header(title = str_c(enter_name, ": ", enter_season, " Season"))
  }
}

# Fantasy Teams -----------------------------------------------------------
# grab team assets
grab_team_assets <- function(enter_roster_id, shiny = FALSE) {
  team_name <- users |>
    filter(roster_id == enter_roster_id) |>
    pull(display_name)

  df <- grab_team_assets_df |>
    filter(roster_id == enter_roster_id) |>
    select(-roster_id)

  if (shiny) {
    df |>
      select(-player_id) |>
      rename("Acquired" = "avenue") |>
      shiny_edit_tables()
  } else {
    df |>
      select(-player_id) |>
      gt::gt() |>
      gtExtras::gt_theme_538(quiet = TRUE) |>
      gt::fmt_number(columns = future_value, decimals = 2) |>
      gt::cols_label(future_value = "Future Value", avenue = "Acquired") |>
      gt::tab_header(title = str_c(team_name, " Future Value"))
  }
}

# position outlook
position_outlook <- function(enter_roster_id, shiny = FALSE) {
  team_name <- users |>
    filter(roster_id == enter_roster_id) |>
    pull(display_name)

  df <- position_outlook_df |>
    filter(roster_id == enter_roster_id) |>
    select(-roster_id)

  if (shiny) {
    df |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538(quiet = TRUE) |>
      gt::fmt_number(columns = c(future_value, realized_value), decimals = 2) |>
      gt::cols_label(
        future_value = "Future Value",
        realized_value = "Realized Value"
      ) |>
      gt::tab_header(title = str_c(team_name, " Position Outlook"))
  }
}

# top contributors
grab_team_contributors <- function(
  enter_roster_id,
  enter_season,
  shiny = FALSE
) {
  team_name <- users |>
    filter(roster_id == enter_roster_id) |>
    pull(display_name)

  df <- value_added |>
    filter(roster_id == enter_roster_id, season %in% enter_season) |>
    group_by(name, position) |>
    summarize(
      weeks = n(),
      healthy = sum(sleeper_points > 0),
      starts = sum(type == "starter"),
      total_value_added = sum(value_added),
      fantasy_points = sum(sleeper_points),
      .groups = "keep"
    ) |>
    arrange(desc(total_value_added)) |>
    ungroup()

  if (shiny) {
    df |> shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538(quiet = TRUE) |>
      gt::fmt_number(
        columns = c(total_value_added, fantasy_points),
        decimals = 2
      ) |>
      gt::cols_label(
        total_value_added = "Total Value Added",
        fantasy_points = "Fantasy Points"
      ) |>
      gt::tab_header(title = str_c(team_name, ": ", enter_season, " Season"))
  }
}

# week by week
grab_team_contributors_weekly <- function(
  enter_roster_id,
  enter_season,
  enter_week,
  shiny = FALSE
) {
  enter_season <- max(enter_season)

  team_name <- users |>
    filter(roster_id == enter_roster_id) |>
    pull(display_name)

  df <- value_added |>
    filter(
      roster_id == enter_roster_id,
      season == enter_season,
      week == enter_week,
      type == "starter"
    ) |>
    select(name, position, projection, sleeper_points, value_added)
  shiny::validate(shiny::need(nrow(df) > 0, "No games for this team in this week."))

  df <- df |>
    mutate(position = factor(position, position_levels)) |>
    arrange(position, desc(value_added)) |>
    adorn_totals()

  if (shiny) {
    df |>
      rename(fantasy_points = sleeper_points) |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538() |>
      gt::fmt_number(
        columns = c(value_added, sleeper_points, projection),
        decimals = 2
      ) |>
      gt::cols_label(
        value_added = "Value Added",
        sleeper_points = "Fantasy Points"
      ) |>
      gt::tab_header(
        title = str_c(
          team_name,
          ": ",
          enter_season,
          " Season Week ",
          enter_week
        )
      )
  }
}

overall_grades <- function(value_avenues, enter_roster_id, shiny = FALSE) {
  team_name <- users |>
    filter(roster_id == enter_roster_id) |>
    pull(display_name)

  df <- value_avenues |>
    filter(roster_id == enter_roster_id) |>
    relocate(
      c(avenue, total_realized_value, total_future_value),
      value_over_expected
    ) |>
    select(-roster_id) |>
    arrange(avenue) |>
    janitor::adorn_totals()

  if (shiny) {
    df |>
      rename(
        realized_value = "total_realized_value",
        future_value = "total_future_value"
      ) |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538() |>
      gt::fmt_number(
        columns = c(
          total_realized_value,
          total_future_value,
          value_over_expected
        ),
        decimals = 2
      ) |>
      gt::cols_label(
        total_realized_value = "Realized Value",
        total_future_value = "Future Value",
        value_over_expected = "Value Over Expected"
      ) |>
      gt::tab_header(title = str_c(team_name, " Avenue Grades"))
  }
}

# top acquisitions
top_acquisitions <- function(
  acquisitions,
  enter_roster_id,
  enter_avenue = "All",
  shiny = FALSE
) {
  enter_avenue <- if_else(enter_avenue == "All", " ", enter_avenue)

  team_name <- users |>
    filter(roster_id == enter_roster_id) |>
    pull(display_name)

  df <- acquisitions |>
    filter(str_detect(avenue, enter_avenue), roster_id == enter_roster_id) |>
    arrange(desc(value_over_expected)) |>
    # slice_max(value_over_expected, n = 5) |>
    select(-roster_id, -total_value)

  if (shiny) {
    df |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538(quiet = TRUE) |>
      gt::fmt_number(
        columns = c(realized_value, future_value, value_over_expected),
        decimals = 2
      ) |>
      gt::cols_label(
        realized_value = "Realized Value",
        future_value = "Future Value",
        value_over_expected = "Value Over Expected"
      ) |>
      gt::tab_header(title = str_c(team_name, " Top Acquisitions"))
  }
}


# worst acquisitions
worst_acquisitions <- function(
  acquisitions,
  enter_roster_id,
  enter_avenue = "All",
  shiny = FALSE
) {
  enter_avenue <- if_else(enter_avenue == "All", " ", enter_avenue)

  team_name <- users |>
    filter(roster_id == enter_roster_id) |>
    pull(display_name)

  df <- acquisitions |>
    filter(str_detect(avenue, enter_avenue), roster_id == enter_roster_id) |>
    # slice_min(value_over_expected, n = 5) |>
    select(-roster_id, -total_value) |>
    arrange(value_over_expected)

  if (shiny) {
    df |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538(quiet = TRUE) |>
      gt::fmt_number(
        columns = c(realized_value, future_value, value_over_expected),
        decimals = 2
      ) |>
      gt::cols_label(
        realized_value = "Realized Value",
        future_value = "Future Value",
        value_over_expected = "Value Over Expected"
      ) |>
      gt::tab_header(title = str_c(team_name, " Worst Acquisitions"))
  }
}

# team composition
team_composition <- function(player_avenues, enter_roster_id, shiny = FALSE) {
  team_name <- users |>
    filter(roster_id == enter_roster_id) |>
    pull(display_name)

  df <- player_avenues |>
    filter(roster_id == enter_roster_id) |>
    mutate(
      avenue_type = case_when(
        str_detect(avenue, "initial draft") ~ "initial draft",
        str_detect(avenue, "rookie draft") ~ "rookie draft",
        str_detect(avenue, "transaction") ~ "transaction",
        str_detect(avenue, "trade") ~ "trade",
        str_detect(avenue, "own pick") ~ "own pick",
        .default = NA
      )
    ) |>
    group_by(avenue_type) |>
    summarize(future_value = sum(future_value)) |>
    mutate(proportion = 100 * future_value / sum(future_value)) # percent

  if (shiny) {
    df |>
      rename(avenue = avenue_type) |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538(quiet = TRUE) |>
      gt::fmt_number(columns = c(future_value), decimals = 2) |>
      gt::cols_label(avenue_type = "Avenue", future_value = "Future Value") |>
      gt::tab_header(title = str_c(team_name, " Team Composition"))
  }
}

# a team's bio for the Fantasy Teams page, one row per stat (label, value, a detail line,
# and link: where clicking it goes, see tile_links in app.R) in display order: this season
# (record, future value, playoff odds, Elo), then all time (record, championships,
# playoff berths, composite rating)
team_bio <- function(enter_team) {
  ordinal <- function(n) {
    suffix <- case_when(
      n %% 100 %in% 11:13 ~ "th",
      n %% 10 == 1 ~ "st",
      n %% 10 == 2 ~ "nd",
      n %% 10 == 3 ~ "rd",
      TRUE ~ "th"
    )
    str_c(n, suffix)
  }
  rank_of <- function(df, value_col) {
    df |>
      mutate(rank = min_rank(desc(.data[[value_col]]))) |>
      filter(team == enter_team)
  }
  record <- function(games) {
    wins <- sum(games$result == "win")
    losses <- sum(games$result == "loss")
    ties <- sum(games$result == "tie")
    str_c(wins, "-", losses, if (ties > 0) str_c("-", ties))
  }
  count_for <- function(df, col) {
    n <- df[[col]][df$team == enter_team]
    if (length(n) == 0 || is.na(n[1])) 0 else n[1]
  }

  games <- wins_df |> filter(team == enter_team)
  regular <- games |> filter(type == "regular season")
  playoff_games <- games |> filter(type == "winner's bracket")
  n_teams <- nrow(users)

  # this season's record and place in the standings (wins, then points for)
  this_season <- max(wins_df$season)
  current <- regular |> filter(season == this_season)
  standing <- wins_df |>
    filter(season == this_season, type == "regular season") |>
    summarize(wins = sum(result == "win"), points = sum(points), .by = team) |>
    arrange(desc(wins), desc(points)) |>
    mutate(rank = row_number()) |>
    filter(team == enter_team)

  # playoff odds for the first simulated season (Future Standings)
  odds_season <- names(playoff_odds)[2]
  playoff <- playoff_odds |>
    select(team, odds = all_of(odds_season)) |>
    rank_of("odds")
  odds_label <- case_when(
    playoff$odds > 99 & playoff$odds < 100 ~ ">99%",
    playoff$odds > 0 & playoff$odds < 1 ~ "<1%",
    TRUE ~ str_c(round(playoff$odds), "%")
  )

  elo <- weekly_elo |>
    slice_max(date_hide, n = 1, with_ties = FALSE, by = team) |>
    rank_of("elo")
  composite <- total_success |> rank_of("composite_rating")
  future <- all_assets_summary_df |> rank_of("total_future_value")

  berths <- count_for(playoffs_df, "playoff_berths")
  finals <- count_for(finals_df, "finals_appearances")
  titles <- count_for(championships_df, "championships")

  tibble(
    label = c(
      "Current record",
      "Future value",
      "Playoff odds",
      "Elo rating",
      "All-time record",
      "Championships",
      "Playoff berths",
      "Composite rating"
    ),
    value = c(
      record(current),
      scales::comma(future$total_future_value, accuracy = 1),
      odds_label,
      scales::comma(elo$elo, accuracy = 1),
      record(regular),
      as.character(titles),
      as.character(berths),
      scales::comma(composite$composite_rating, accuracy = .1)
    ),
    detail = c(
      str_c(this_season, " season, ", ordinal(standing$rank), " of ", n_teams),
      str_c(ordinal(future$rank), " of ", n_teams, " in total assets"),
      str_c(odds_season, " season, ", ordinal(playoff$rank), " of ", n_teams),
      str_c(ordinal(elo$rank), " of ", n_teams),
      str_c("regular season, ", round(100 * mean(regular$result == "win")), "% wins"),
      str_c(finals, if_else(finals == 1, " finals appearance", " finals appearances")),
      if_else(
        nrow(playoff_games) > 0,
        str_c(record(playoff_games), " in playoff games"),
        "no playoff games yet"
      ),
      str_c(ordinal(composite$rank), " of ", n_teams)
    ),
    link = c(
      "records_season",
      "future_assets",
      "playoff_odds",
      "elo",
      "records_all",
      "championships",
      "playoff_berths",
      "composite"
    )
  )
}

# Draft Grades ------------------------------------------------------------

# best picks- lol we vastly undervalued rookie picks
best_picks <- function(enter_draft, shiny, enter_team = "All teams") {
  enter_draft <- if_else(enter_draft == "All", " ", enter_draft)

  df <- picks_df |>
    filter(str_detect(draft, enter_draft)) |>
    left_join(users, by = join_by(roster_id)) |>
    filter(enter_team == "All teams" | display_name == enter_team) |>
    select(
      display_name,
      pick_no,
      name,
      value_over_expected,
      position,
      realized_value,
      future_value
    ) |>
    arrange(desc(value_over_expected))

  if (shiny) {
    df |>
      rename(
        team_name = display_name,
        pick = pick_no
      ) |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538() |>
      gt::fmt_number(
        columns = c(value_over_expected, realized_value, future_value),
        decimals = 2
      ) |>
      gt::cols_label(
        display_name = "Team Name",
        value_over_expected = "Value Over Expected",
        realized_value = "Realized Value",
        future_value = "Future Value",
        pick_no = "Pick"
      ) |>
      gt::tab_header(title = str_c(str_to_title(enter_draft), " Best Picks"))
  }
}

# worst picks - some massive first round busts
worst_picks <- function(enter_draft, shiny, enter_team = "All teams") {
  enter_draft <- if_else(enter_draft == "All", " ", enter_draft)

  df <- picks_df |>
    filter(str_detect(draft, enter_draft)) |>
    left_join(users, by = join_by(roster_id)) |>
    filter(enter_team == "All teams" | display_name == enter_team) |>
    select(
      display_name,
      pick_no,
      name,
      value_over_expected,
      position,
      realized_value,
      future_value
    ) |>
    arrange(value_over_expected)

  if (shiny) {
    df |>
      rename(
        team_name = display_name,
        pick = pick_no
      ) |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538() |>
      gt::fmt_number(
        columns = c(value_over_expected, realized_value, future_value),
        decimals = 2
      ) |>
      gt::cols_label(
        display_name = "Team Name",
        value_over_expected = "Value Over Expected",
        realized_value = "Realized Value",
        future_value = "Future Value",
        pick_no = "Pick"
      ) |>
      gt::tab_header(title = str_c(str_to_title(enter_draft), " Worst Picks"))
  }
}

draft_rankings <- function(enter_draft, shiny) {
  enter_draft <- if_else(enter_draft == "All", " ", enter_draft)

  df <- picks_df |>
    filter(str_detect(draft, enter_draft)) |>
    left_join(users, by = join_by(roster_id)) |>
    group_by(display_name) |>
    summarize(
      realized_value = sum(realized_value, na.rm = TRUE),
      future_value = sum(future_value, na.rm = TRUE),
      value_over_expected = sum(value_over_expected, na.rm = TRUE)
    ) |>
    arrange(desc(value_over_expected))

  if (shiny) {
    df |>
      rename(team_name = display_name) |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538() |>
      gt::fmt_number(
        columns = c(value_over_expected, realized_value, future_value),
        decimals = 2
      ) |>
      gt::cols_label(
        display_name = "Team Name",
        value_over_expected = "Value Over Expected",
        realized_value = "Realized Value",
        future_value = "Future Value"
      ) |>
      gt::tab_header(title = str_c(str_to_title(enter_draft), " Draft Grades"))
  }
}

# a player's weekly results in one season, one bar per week split into replacement level
# and value added (points = replacement + value added, for weeks he started):
#   gray up to the replacement level and blue above it when he beat replacement
#   red when he fell short, with a dashed line at the replacement level
#   hollow bars for bench weeks (no value added); orange dots are his projection
weekly_results <- function(va_data, enter_id, enter_season) {
  player_games <- va_data |>
    filter(player_id == enter_id, season == max(enter_season))
  shiny::validate(shiny::need(
    nrow(player_games) > 0,
    str_c("This player wasn't on a roster in ", max(enter_season), ".")
  ))
  enter_name <- player_games$name[1]

  signed <- function(x) str_c(if_else(x >= 0, "+", ""), round(x, 1))
  weeks <- player_games |>
    mutate(
      started = type == "starter",
      replacement = sleeper_points - value_added,
      xmin = week - .35,
      xmax = week + .35,
      text = if_else(
        started,
        str_c(
          "Week ", week, " (started for ", display_name, ")",
          "<br>Points: ", round(sleeper_points, 1),
          "<br>Replacement level: ", round(replacement, 1),
          "<br>Value added: ", signed(value_added),
          "<br>Projection: ", round(projection, 1)
        ),
        str_c(
          "Week ", week, " (bench for ", display_name, ")",
          "<br>Points: ", round(sleeper_points, 1),
          "<br>Projection: ", round(projection, 1)
        )
      )
    )

  above <- weeks |> filter(started, value_added >= 0)
  below <- weeks |> filter(started, value_added < 0)
  bench <- weeks |> filter(!started)

  # layers are added only when they have weeks to draw (plotly fails on empty layers)
  p <- ggplot(weeks) +
    geom_hline(yintercept = 0, color = "grey60")

  # beat replacement: replacement level (gray) plus value added (blue)
  if (nrow(above) > 0) {
    p <- p +
      geom_rect(
        data = above,
        aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = replacement, text = text),
        fill = "#c3c2b7"
      ) +
      geom_rect(
        data = above,
        aes(xmin = xmin, xmax = xmax, ymin = replacement, ymax = sleeper_points, text = text),
        fill = "#2a78d6"
      )
  }
  # fell short of replacement: red bar, dashed line at the replacement level
  if (nrow(below) > 0) {
    p <- p +
      geom_rect(
        data = below,
        aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = sleeper_points, text = text),
        fill = "#e34948"
      ) +
      geom_segment(
        data = below,
        aes(x = xmin, xend = xmax, y = replacement, yend = replacement, text = text),
        linetype = "dashed",
        color = "#52514e",
        linewidth = .6
      )
  }
  # bench weeks
  if (nrow(bench) > 0) {
    p <- p +
      geom_rect(
        data = bench,
        aes(xmin = xmin, xmax = xmax, ymin = 0, ymax = sleeper_points, text = text),
        fill = NA,
        color = "#8a8980",
        linewidth = .4
      )
  }
  # projection
  p <- p +
    geom_line(aes(x = week, y = projection), color = "#eb6834", linewidth = .4) +
    geom_point(aes(x = week, y = projection, text = text), color = "#eb6834", size = 1.8) +
    scale_x_continuous(
      breaks = scales::breaks_width(1),
      limits = c(.5, max(weeks$week) + .5),
      expand = c(0, 0)
    ) +
    labs(
      title = str_c(enter_name, ": ", max(enter_season), " Weekly Results"),
      x = "Week",
      y = "Fantasy points"
    ) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank())

  as_plotly(p, tooltip = "text") |>
    plotly::layout(showlegend = FALSE)
}

# Trade Grades ------------------------------------------------------------

inspect_individual_trade <- function(trade_id, shiny = FALSE) {
  title <- total_trade_value[[trade_id]] |>
    select(team_name) |>
    distinct() |>
    map_chr(~ str_c(.x, collapse = ", ")) %>%
    str_c(
      total_trade_value[[trade_id]]$season[1],
      " W",
      total_trade_value[[trade_id]]$week[1],
      " Trade between ",
      .
    )

  # what each team received: players, picks, and its own roster size adjustment (a
  # partner's adjustment counts against the team in its grade but isn't listed)
  df <- total_trade_value[[trade_id]] |>
    filter(type == "add") |>
    select(-season, -week, -type, -player_id) |>
    group_by(team_name) |>
    group_map(~ .x |> adorn_totals("row"), .keep = TRUE) |>
    bind_rows()

  if (shiny) {
    df |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538(quiet = TRUE) |>
      gt::fmt_number(
        columns = c(future_value, realized_value, total_value),
        decimals = 2
      ) |>
      gt::cols_label(
        team_name = "Team",
        future_value = "Future Value",
        realized_value = "Realized Value",
        total_value = "Total Value"
      ) |>
      gt::tab_header(title = title)
  }
}

# Transaction Grades ------------------------------------------------------

inspect_individual_transaction <- function(transaction_id, shiny = FALSE) {
  title <- total_transaction_value[[transaction_id]]$team_name[1] |>
    str_c(
      "'s ",
      total_transaction_value[[transaction_id]]$season[1],
      " W",
      total_transaction_value[[transaction_id]]$week[1],
      " Transaction"
    )

  df <- total_transaction_value[[transaction_id]] |>
    mutate(action = if_else(type == "add", "+", "-")) |>
    select(
      action,
      name,
      position,
      realized_value,
      future_value,
      total_value
    ) |>
    adorn_totals("row")

  if (shiny) {
    df |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538(quiet = TRUE) |>
      gt::fmt_number(
        columns = c(future_value, realized_value, total_value),
        decimals = 2
      ) |>
      gt::cols_label(
        future_value = "Future Value",
        realized_value = "Realized Value",
        total_value = "Total Value"
      ) |>
      gt::tab_header(title = title)
  }
}

# Matchups ----------------------------------------------------------------
# function that gets matchup records

team_matchup_record <- function(
  team_records_df,
  enter_team,
  enter_round,
  enter_seasons,
  shiny
) {
  if ("All" %in% enter_round) {
    enter_round <- unique(team_records_df$round)
  }

  if (missing(enter_seasons)) {
    enter_seasons <- team_records_df |> pull(season) |> unique()
  }

  games <- team_records_df |>
    filter(
      team == enter_team,
      round %in% enter_round,
      season %in% enter_seasons
    )
  shiny::validate(shiny::need(nrow(games) > 0, "No games match these filters."))

  # record and points for a set of games
  record <- function(df) {
    df |>
      summarize(
        games = n(),
        wins = sum(outcome == "win"),
        losses = sum(outcome == "loss"),
        `win %` = 100 * wins / games,
        `points for` = sum(points),
        `points against` = sum(opp_points),
        `avg points for` = mean(points),
        `avg points against` = mean(opp_points)
      )
  }

  # one row per opponent, then the total over all games
  df <- bind_rows(
    games |>
      group_by(opponent) |>
      record() |>
      arrange(desc(wins), losses),
    games |>
      record() |>
      mutate(opponent = "Total")
  )

  if (shiny) {
    df |>
      shiny_edit_tables()
  } else {
    df |>
      gt::gt() |>
      gtExtras::gt_theme_538(quiet = TRUE)
  }
}

# Player Rankings -----------------------------------------------------------

top_future_value_player <- function(player_total_value, enter_position) {
  if ("All" %in% enter_position) {
    enter_position <- unique(player_total_value$position)
  }

  player_total_value |>
    filter(position %in% enter_position) |>
    mutate(
      realized_value = rowSums(pick(contains("sva_"))),
      age = lubridate::time_length(
        lubridate::interval(birth_date, today()),
        unit = "years"
      )
    ) |>
    select(name, position, age, realized_value, future_value) |>
    arrange(desc(future_value)) |>
    shiny_edit_tables()
}

# future value over time for the selected players (by player_id). With moves (a player's
# team changes from player_moves.csv), dashed lines mark each trade, add, and drop; hover
# the marker at the top for what happened, and click it to open that trade or
# transaction (key = "tab|id", read in app.R from the plot's source)
plot_over_time <- function(
  future_value_time,
  enter_ids,
  moves = NULL,
  source = "A"
) {
  df <- future_value_time |>
    filter(player_id %in% enter_ids, !is.na(future_value)) |>
    mutate(
      text = str_c(name, "<br>", format(date, "%b %e, %Y"), "<br>Future value: ", round(future_value, 1))
    )

  p <- ggplot(df) +
    geom_line(aes(x = date, y = future_value, color = name, group = name, text = text)) +
    labs(x = "Date", y = "Future value") +
    theme(legend.position = "none")

  if (!is.null(moves) && nrow(df) > 0) {
    top <- max(df$future_value) * 1.08
    bottom <- min(0, min(df$future_value))
    marks <- moves |>
      filter(player_id %in% enter_ids, date >= min(df$date), date <= max(df$date)) |>
      summarize(
        text = str_c(format(first(date), "%b %e, %Y"), "<br>", str_c(label, collapse = "<br>")),
        key = str_c(first(tab), "|", first(target_id)),
        .by = date
      )
    if (nrow(marks) > 0) {
      p <- p +
        geom_segment(
          data = marks,
          aes(x = date, xend = date, y = bottom, yend = top),
          linetype = "dashed",
          color = "grey55",
          linewidth = .4
        ) +
        geom_point(
          data = marks,
          aes(x = date, y = top, text = str_c(text, "<br><i>Click to open the grade</i>"), key = key),
          shape = 25,
          size = 2.6,
          fill = "#52514e",
          color = "#52514e"
        )
    }
  }

  # the dashed lines ignore the mouse: each one ends exactly at its marker, so otherwise
  # it takes the marker's hover and click (and the click has no trade or transaction)
  chart <- as_plotly(p, tooltip = "text", source = source) |> plotly_build()
  chart$x$data <- map(chart$x$data, \(trace) {
    if (identical(trace$line$dash, "dash")) trace$hoverinfo <- "skip"
    trace
  })
  chart
}

# future value over time for a player and the four players closest to him in future
# value at his position (two above and two below when possible)
comparable_players <- function(
  future_value_time,
  player_total_value,
  enter_id
) {
  player <- player_total_value |>
    filter(player_id == enter_id, !is.na(future_value))
  shiny::validate(shiny::need(
    nrow(player) == 1,
    "This player has no current future value to compare."
  ))

  similar_players <- player_total_value |>
    filter(position == player$position, !is.na(future_value)) |>
    arrange(desc(future_value))

  n <- nrow(similar_players)
  player_row <- match(enter_id, similar_players$player_id)
  first_row <- max(1, min(player_row - 2, n - 4))
  ids <- similar_players$player_id[first_row:min(n, first_row + 4)]

  plot_over_time(future_value_time, ids)
}

# Team Rankings -----------------------------------------------------------

graph_elo <- function(weekly_elo, highlight = NULL) {
  elo <- weekly_elo |>
    mutate(
      season = 2000 + as.numeric(str_extract(date, "^\\d+")),
      week = as.numeric(str_remove(date, "^\\d+w")),
      hover = str_c(team, "<br>", season, " week ", week, "<br>Elo ", round(elo))
    )
  # each season starts at its week 0 row
  season_starts <- elo |>
    filter(week == 0) |>
    distinct(season, date_hide)

  p <- elo |>
    ggplot(aes(x = date_hide, y = elo, color = team, group = team, text = hover)) +
    geom_vline(
      data = season_starts,
      aes(xintercept = date_hide),
      linetype = "dashed",
      color = "grey70"
    ) +
    team_lines(elo, highlight) +
    scale_x_continuous(
      breaks = season_starts$date_hide,
      labels = season_starts$season
    ) +
    labs(x = "", y = "Elo", title = "Team Elo") +
    theme(legend.position = "none", panel.grid.minor = element_blank())

  as_plotly(p, tooltip = "text")
}

# compute win probability of two teams
elo_win_probability <- function(team1_elo_df, team2_elo_df) {
  elo_diff <- team1_elo_df$elo - team2_elo_df$elo

  perc <- (1 / (10^(-elo_diff / 400) + 1))

  bind_rows(team1_elo_df, team2_elo_df) |>
    ungroup() |>
    mutate(
      win_probability = 100 * c(perc, 1 - perc)
    ) |>
    select(team, elo, win_probability) |>
    shiny_edit_tables()
}

# History -----------------------------------------------------------------

# compute most wins
compute_most_wins <- function(wins_df, enter_round, enter_season) {
  if ("All" %in% enter_round) {
    enter_round <- unique(wins_df$type)
  }

  wins_df |>
    filter(type %in% enter_round, season %in% enter_season) |>
    group_by(team) |>
    summarize(
      wins = sum(result == "win"),
      losses = sum(result == "loss"),
      games = n()
    ) |>
    mutate(win_percentage = 100 * wins / games) |> # numeric, so it sorts correctly
    select(team, wins, losses, win_percentage) |>
    arrange(desc(wins)) |>
    shiny_edit_tables()
}

# compute total points scored
compute_total_points <- function(wins_df, enter_round, enter_season) {
  if ("All" %in% enter_round) {
    enter_round <- unique(wins_df$type)
  }

  wins_df |>
    filter(type %in% enter_round, season %in% enter_season) |>
    group_by(team) |>
    summarize(
      points_for = sum(points),
      points_against = sum(opp_points),
      average_points = mean(points)
    ) |>
    select(team, points_for, average_points, points_against) |>
    arrange(desc(average_points)) |>
    shiny_edit_tables()
}

# compute most points scored in a game
highest_team_total <- function(wins_df, enter_round, enter_season) {
  if ("All" %in% enter_round) {
    enter_round <- unique(wins_df$type)
  }

  wins_df |>
    arrange(desc(points)) |>
    filter(type %in% enter_round, season %in% enter_season) |>
    mutate(date = str_c(season, " Week ", week), index = row_number()) %>%
    filter(index < 51 | index > nrow(.) - 50) |>
    select(team, points, date, opponent) |>
    shiny_edit_tables()
}

# fantasy points scored as a starter in the selected seasons
compute_total_points_player <- function(
  value_added,
  wins_df,
  enter_round,
  enter_season,
  enter_position
) {
  if ("All" %in% enter_round) {
    enter_round <- unique(wins_df$type)
  }

  if ("All" %in% enter_position) {
    enter_position <- unique(value_added$position)
  }

  value_added |>
    left_join(
      wins_df |> select(season, week, type, roster_id),
      by = join_by(season, week, roster_id)
    ) |>
    filter(
      type.x == "starter", # points count only when the player was started
      type.y %in% enter_round,
      season %in% enter_season,
      position %in% enter_position
    ) |>
    group_by(name) |>
    summarize(total_fantasy_points = sum(sleeper_points)) |>
    arrange(desc(total_fantasy_points)) |>
    slice_max(total_fantasy_points, n = 100) |>
    shiny_edit_tables()
}

# compute total value added in season
compute_value_added_player <- function(
  value_added,
  wins_df,
  enter_round,
  enter_season,
  enter_position
) {
  if ("All" %in% enter_round) {
    enter_round <- unique(wins_df$type)
  }

  if ("All" %in% enter_position) {
    enter_position <- unique(value_added$position)
  }

  value_added |>
    left_join(
      wins_df |> select(season, week, type, roster_id),
      by = join_by(season, week, roster_id)
    ) |>
    filter(
      type.y %in% enter_round,
      season %in% enter_season,
      position %in% enter_position
    ) |>
    group_by(name) |>
    summarize(realized_value = sum(value_added)) |>
    arrange(desc(realized_value)) |>
    slice_max(realized_value, n = 100) |>
    shiny_edit_tables()
}

# most fantasy points in a game as a starter
highest_player_total <- function(
  value_added,
  wins_df,
  enter_round,
  enter_season,
  enter_position
) {
  if ("All" %in% enter_round) {
    enter_round <- unique(wins_df$type)
  }

  if ("All" %in% enter_position) {
    enter_position <- unique(value_added$position)
  }

  value_added |>
    left_join(
      wins_df |> select(season, week, type, roster_id),
      by = join_by(season, week, roster_id)
    ) |>
    filter(
      type.x == "starter", # points count only when the player was started
      type.y %in% enter_round,
      season %in% enter_season,
      position %in% enter_position
    ) |>
    arrange(desc(sleeper_points)) |>
    mutate(date = str_c(season, " Week ", week)) |>
    rename(fantasy_points = sleeper_points, team = display_name) |>
    select(name, fantasy_points, team, date) |>
    slice_max(fantasy_points, n = 100) |>
    shiny_edit_tables()
}

# Trade Machine -----------------------------------------------------------
# grades a trade: team1 sends team1_players and team2 sends team2_players (name_codes from
# assets_df). Each team's assets are looked up on its own roster. A team that receives
# more players than it sends must drop players, and one that sends more can add free
# agents, valued with roster_spot_value (picks take no roster spot).
grade_trade_wrapper <- function(
  assets_df,
  roster_spot_value,
  team1,
  team1_players,
  team2,
  team2_players
) {
  team1_assets_lost <- assets_df |>
    filter(display_name == team1, name_code %in% team1_players)
  team2_assets_lost <- assets_df |>
    filter(display_name == team2, name_code %in% team2_players)

  team1_assets_gained <- team2_assets_lost |>
    mutate(team = team1) |>
    select(team, name, position, future_value, upcoming_year)

  team2_assets_gained <- team1_assets_lost |>
    mutate(team = team2) |>
    select(team, name, position, future_value, upcoming_year)

  # roster spots: n spots of one type (add = spot gained, drop = spot lost)
  spot_rows <- function(team, spot_type, n) {
    roster_spot_value |>
      filter(type == spot_type) |>
      transmute(
        team = team,
        name = "roster size adjustment",
        position = if_else(spot_type == "add", "gained", "lost"),
        future_value = future_value * n,
        upcoming_year = upcoming_year * n
      )
  }

  # players team1 sends minus players team2 sends
  roster_size_adj <- sum(!is.na(team1_assets_lost$player_id)) -
    sum(!is.na(team2_assets_lost$player_id))

  if (roster_size_adj > 0) {
    team1_assets_gained <- bind_rows(
      team1_assets_gained,
      spot_rows(team1, "add", roster_size_adj)
    )
    team2_assets_gained <- bind_rows(
      team2_assets_gained,
      spot_rows(team2, "drop", roster_size_adj)
    )
  } else if (roster_size_adj < 0) {
    team1_assets_gained <- bind_rows(
      team1_assets_gained,
      spot_rows(team1, "drop", -roster_size_adj)
    )
    team2_assets_gained <- bind_rows(
      team2_assets_gained,
      spot_rows(team2, "add", -roster_size_adj)
    )
  }

  # the upcoming season is the current season in season and the next one in the offseason
  upcoming_label <- first(assets_df$upcoming_label, default = "Current Season")

  overall_value <- sum(team1_assets_gained$future_value) -
    sum(team2_assets_gained$future_value)
  ov_statement <- str_c(
    "Trade Total Future Value Favors: ",
    if_else(overall_value > 0, team1, team2),
    " (",
    round(abs(overall_value), digits = 2),
    ")"
  )

  immediate_value <- sum(team1_assets_gained$upcoming_year) -
    sum(team2_assets_gained$upcoming_year)
  iv_statement <- str_c(
    "Trade ",
    upcoming_label,
    " Value Favors: ",
    if_else(immediate_value > 0, team1, team2),
    " (",
    round(abs(immediate_value), digits = 2),
    ")"
  )

  # each table ends with its total
  add_total <- function(df, team) {
    bind_rows(
      df,
      tibble(
        team = team,
        name = "Total",
        future_value = sum(df$future_value),
        upcoming_year = sum(df$upcoming_year)
      )
    )
  }

  list(
    "team1" = add_total(team1_assets_gained, team1),
    "team2" = add_total(team2_assets_gained, team2),
    "ov_statement" = ov_statement,
    "iv_statement" = iv_statement,
    "ov_value" = abs(overall_value),
    "ov_favor" = if_else(overall_value > 0, team1, team2),
    "iv_value" = abs(immediate_value),
    "iv_favor" = if_else(immediate_value > 0, team1, team2),
    "upcoming_label" = upcoming_label
  )
}

graph_trade <- function(
  team1_assets_received,
  team2_assets_received,
  upcoming_label = "Current Season"
) {
  df <- bind_rows(team1_assets_received, team2_assets_received) |>
    filter(name == "Total") |>
    select(team, future_value, upcoming_year) |>
    pivot_longer(
      cols = c(future_value, upcoming_year),
      names_to = "type",
      values_to = "value"
    ) |>
    mutate(
      type = factor(
        if_else(type == "future_value", "Future Value", str_c(upcoming_label, " Value")),
        c(str_c(upcoming_label, " Value"), "Future Value")
      ),
      text = str_c(team, " receives<br>", type, ": ", round(value, 1))
    )

  p <- ggplot(df, aes(x = type, y = value, fill = team, text = text)) +
    geom_col(position = position_dodge(width = .8), width = .75) +
    scale_fill_team() +
    labs(x = NULL, y = "Value received", fill = NULL)

  as_plotly(p, tooltip = "text") |>
    plotly::layout(legend = list(orientation = "h", x = 0, y = 1.1))
}

# Over time charts ----------------------------------------------------------
# values and grades on every KTC date (the scripts' *_time.csv files)

# asset colors: the first five categorical slots in fixed order (validated with the
# dataviz palette checks; QB to TE match position order, picks last)
asset_colors <- c(QB = "#2a78d6", RB = "#eb6834", WR = "#1baf7a", TE = "#eda100", Picks = "#e87ba4")

# a dashed line marking when a trade or transaction went through, labeled just above the
# plot. Added after the chart is built, since ggplotly replaces the shapes it builds with
# its own (and it draws dates as days since 1970 on a numeric axis)
mark_move <- function(chart, date, label) {
  x <- as.numeric(date)
  chart <- plotly::plotly_build(chart)
  chart$x$layout$shapes <- c(chart$x$layout$shapes, list(list(
    type = "line", xref = "x", x0 = x, x1 = x, yref = "paper", y0 = 0, y1 = 1,
    line = list(color = "#8a8980", dash = "dash", width = 1)
  )))
  chart$x$layout$annotations <- c(chart$x$layout$annotations, list(list(
    x = x, xref = "x", y = 1, yref = "paper", text = label, showarrow = FALSE,
    xanchor = "center", yanchor = "bottom", font = list(color = "#52514e")
  )))
  chart
}

# a team's most valuable players in the selected seasons (n_top by realized value: value
# added while on the team, as in the Season table), each a line of his running total by
# week. A line breaks while the player is off the team and ends when he leaves.
plot_realized_value_time <- function(enter_roster_id, enter_season, n_top = 10) {
  df <- value_added |>
    filter(roster_id == enter_roster_id, season %in% enter_season)
  shiny::validate(shiny::need(nrow(df) > 0, "No realized value in these seasons yet."))

  # every week played in the selected seasons, in order
  weeks <- value_added |>
    filter(season %in% enter_season) |>
    distinct(season, week) |>
    arrange(season, week) |>
    mutate(
      index = row_number(),
      label = if (n_distinct(season) > 1) str_c(season, " W", week) else str_c("Week ", week)
    )

  top <- df |>
    summarize(total = sum(value_added), .by = c(player_id, name, position)) |>
    slice_max(total, n = n_top, with_ties = FALSE)

  # each player's running total on every week he was on the team, blank otherwise
  lines <- df |>
    semi_join(top, by = join_by(player_id)) |>
    summarize(week_value = sum(value_added), .by = c(player_id, season, week)) |>
    right_join(
      expand_grid(player_id = top$player_id, weeks),
      by = join_by(player_id, season, week)
    ) |>
    arrange(player_id, index) |>
    mutate(
      realized = cumsum(coalesce(week_value, 0)),
      realized = if_else(is.na(week_value), NA, realized),
      .by = player_id
    ) |>
    left_join(top, by = join_by(player_id)) |>
    mutate(
      text = str_c(
        "<b>", name, "</b> (", position, ")<br>",
        if_else(str_detect(label, "^Week"), str_c(enter_season[1], " ", label), label),
        "<br>Realized value: ", round(realized, 1),
        "<br>That week: ", if_else(week_value >= 0, "+", ""), round(week_value, 1)
      )
    )

  # label every week, or every few weeks when there are many
  every <- ceiling(nrow(weeks) / 18)
  ticks <- weeks |> filter((index - 1) %% every == 0)

  chart <- plotly::plot_ly()
  for (i in seq_len(nrow(top))) {
    chart <- chart |>
      plotly::add_trace(
        data = filter(lines, player_id == top$player_id[i]),
        x = ~index,
        y = ~realized,
        name = top$name[i],
        type = "scatter",
        mode = "lines",
        connectgaps = FALSE,
        line = list(color = team_palette[i], width = 2),
        text = ~text,
        hovertemplate = "%{text}<extra></extra>"
      )
  }

  chart |>
    plotly::layout(
      font = list(family = font_stack),
      hovermode = "closest",
      xaxis = list(
        title = "",
        tickmode = "array",
        tickvals = ticks$index,
        ticktext = ticks$label,
        showgrid = FALSE,
        zeroline = FALSE
      ),
      yaxis = list(title = "Realized value", gridcolor = "#ebebeb", zeroline = TRUE, zerolinecolor = "#c8c8c8"),
      legend = list(traceorder = "normal")
    )
}

# a team's future value by date, stacked by position and picks, with a black dotted line
# at each rookie draft (rookie_draft_dates). Built directly in plotly (not ggplotly, whose
# stacked areas carry one tooltip per area): hovering anywhere shows every asset's value
# and the team total on that date.
plot_team_value_time <- function(team_value_time, enter_team) {
  df <- team_value_time |>
    filter(team == enter_team)
  shiny::validate(shiny::need(nrow(df) > 0, "No values over time yet (Fantasy Teams.R)."))
  drafts <- rookie_draft_dates |>
    filter(between(date, min(df$date), max(df$date)))

  chart <- plotly::plot_ly()
  for (a in names(asset_colors)) {
    chart <- chart |>
      plotly::add_trace(
        data = filter(df, asset == a) |> arrange(date),
        x = ~date,
        y = ~future_value,
        name = a,
        type = "scatter",
        mode = "lines",
        stackgroup = "assets",
        fillcolor = asset_colors[[a]],
        line = list(color = asset_colors[[a]], width = .5),
        hovertemplate = str_c(a, ": %{y:.0f}<extra></extra>")
      )
  }

  # the total: an invisible line along the top of the stack, for the hover only
  chart |>
    plotly::add_trace(
      data = summarize(df, total = sum(future_value), .by = date) |> arrange(date),
      x = ~date,
      y = ~total,
      name = "Total",
      type = "scatter",
      mode = "lines",
      line = list(color = "rgba(0,0,0,0)"),
      showlegend = FALSE,
      hovertemplate = "<b>Total: %{y:.0f}</b><extra></extra>"
    ) |>
    plotly::layout(
      font = list(family = font_stack),
      shapes = map(drafts$date, \(d) {
        list(
          type = "line", xref = "x", yref = "paper", x0 = d, x1 = d, y0 = 0, y1 = 1,
          line = list(color = "black", dash = "dot", width = 1.5)
        )
      }),
      annotations = map2(drafts$date, drafts$season, \(d, s) {
        list(
          x = d, y = 1, xref = "x", yref = "paper", text = str_c(s, " rookie draft"),
          showarrow = FALSE, xanchor = "left", yanchor = "top", xshift = 3,
          font = list(size = 11, color = "#555555")
        )
      }),
      hovermode = "x unified",
      hoverdistance = -1, # the nearest date wherever the mouse is (dates were sparse in 2024)
      xaxis = list(title = "", hoverformat = "%b %e, %Y", showgrid = TRUE, gridcolor = "#ebebeb"),
      yaxis = list(title = "Future value", gridcolor = "#ebebeb", zeroline = FALSE),
      legend = list(orientation = "h", x = 0, y = 1.08, traceorder = "normal")
    )
}

# each team's draft grade (value over expected) by date, in one draft or all of them
plot_draft_grades_time <- function(draft_grades_time, enter_draft, highlight = NULL) {
  df <- draft_grades_time |>
    filter(enter_draft == "All" | draft == enter_draft) |>
    summarize(value = sum(value_over_expected), .by = c(roster_id, date)) |>
    left_join(users |> select(roster_id, team = display_name), by = join_by(roster_id))
  shiny::validate(shiny::need(nrow(df) > 0, "No grades over time yet (Draft Grades.R)."))

  df <- df |>
    mutate(text = str_c(team, "<br>", format(date, "%b %e, %Y"), "<br>Value over expected: ", round(value, 1)))

  p <- ggplot(df, aes(x = date, y = value, color = team, group = team, text = text)) +
    geom_hline(yintercept = 0, color = "grey60") +
    team_lines(df, highlight) +
    labs(x = NULL, y = "Value over expected") +
    theme(legend.position = "none", panel.grid.minor = element_blank())

  as_plotly(p, tooltip = "text")
}

# each team's value gained in a trade by date, from the first date after the trade
plot_trade_grade_time <- function(trade_grades_time, enter_trade) {
  df <- trade_grades_time |>
    filter(trade_id == enter_trade)
  shiny::validate(shiny::need(nrow(df) > 0, "No grade over time for this trade yet."))

  df <- df |>
    mutate(
      total = realized_value + future_value,
      text = str_c(
        team_name, "<br>", format(date, "%b %e, %Y"),
        "<br>Total: ", round(total, 1),
        "<br>Realized: ", round(realized_value, 1),
        "<br>Future: ", round(future_value, 1)
      )
    )

  p <- ggplot(df, aes(x = date, y = total, color = team_name, group = team_name, text = text)) +
    geom_hline(yintercept = 0, color = "grey60") +
    geom_line() +
    scale_color_team() +
    scale_x_date(limits = c(min(df$trade_date, df$date), max(df$date))) +
    labs(x = NULL, y = "Value gained", color = NULL) +
    theme(panel.grid.minor = element_blank())

  as_plotly(p, tooltip = "text") |>
    plotly::layout(legend = list(orientation = "h", x = 0, y = -0.12)) |>
    mark_move(df$trade_date[1], "Trade")
}

# each team's total value gained from all its trades (or all its transactions) by date,
# one line per team (trade_winners_time or transaction_winners_time, from Trade Grades.R
# and Transaction Grades.R)
plot_winners_time <- function(winners_time, highlight = NULL) {
  shiny::validate(shiny::need(nrow(winners_time) > 0, "No grades over time yet."))

  df <- winners_time |>
    mutate(
      total = realized_value + future_value,
      text = str_c(
        team, "<br>", format(date, "%b %e, %Y"),
        "<br>Total: ", round(total, 1),
        "<br>Realized: ", round(realized_value, 1),
        "<br>Future: ", round(future_value, 1)
      )
    )

  p <- ggplot(df, aes(x = date, y = total, color = team, group = team, text = text)) +
    geom_hline(yintercept = 0, color = "grey60") +
    team_lines(df, highlight) +
    labs(x = NULL, y = "Value gained") +
    theme(legend.position = "none", panel.grid.minor = element_blank())

  as_plotly(p, tooltip = "text")
}

# a transaction's value gained by date, from the first date after it
plot_transaction_grade_time <- function(transaction_grades_time, enter_transaction, team) {
  df <- transaction_grades_time |>
    filter(transaction_id == enter_transaction)
  shiny::validate(shiny::need(nrow(df) > 0, "No grade over time for this transaction yet."))

  df <- df |>
    mutate(
      total = realized_value + future_value,
      text = str_c(
        format(date, "%b %e, %Y"),
        "<br>Total: ", round(total, 1),
        "<br>Realized: ", round(realized_value, 1),
        "<br>Future: ", round(future_value, 1)
      )
    )
  color <- coalesce(unname(team_colors()[team]), "#2a78d6")

  p <- ggplot(df, aes(x = date, y = total, group = 1, text = text)) +
    geom_hline(yintercept = 0, color = "grey60") +
    geom_line(color = color) +
    scale_x_date(limits = c(min(df$transaction_date, df$date), max(df$date))) +
    labs(x = NULL, y = "Value gained") +
    theme(panel.grid.minor = element_blank())

  as_plotly(p, tooltip = "text") |>
    mark_move(df$transaction_date[1], "Transaction")
}

# Future Standings: odds over time and the finish grid -----------------------------

# the four odds the page offers, by the name used in odds_time.csv
odds_choices <- c(
  "Championship" = "champion",
  "Playoffs" = "playoffs",
  "First Round Bye" = "bye",
  "Number 1 Pick" = "n1_pick"
)

# each team's odds (percent) on every date for one season (a draft season for #1 pick)
plot_odds_time <- function(odds_time, enter_odds, enter_season, highlight = NULL) {
  label <- names(odds_choices)[odds_choices == enter_odds]
  df <- odds_time |>
    filter(odds == enter_odds, season == enter_season)
  shiny::validate(shiny::need(nrow(df) > 0, "No odds over time for this season yet."))

  df <- df |>
    mutate(text = str_c(team, "<br>", format(date, "%b %e, %Y"), "<br>", label, " odds: ", perc, "%"))

  p <- ggplot(df, aes(x = date, y = perc, color = team, group = team, text = text)) +
    team_lines(df, highlight) +
    scale_y_continuous(labels = \(x) str_c(x, "%"), limits = c(0, NA)) +
    labs(x = NULL, y = NULL) +
    theme(legend.position = "none", panel.grid.minor = element_blank())

  as_plotly(p, tooltip = "text")
}

# each team's chance (percent) at every final position in one season, teams in order of
# average finish. Cells are shaded by chance on one blue ramp (light to dark, the
# sequential steps of the dataviz palette), with the number in every cell.
finish_grid <- function(finish_odds, enter_season) {
  ordinal <- function(n) {
    str_c(n, case_when(
      n %% 100 %in% 11:13 ~ "th",
      n %% 10 == 1 ~ "st",
      n %% 10 == 2 ~ "nd",
      n %% 10 == 3 ~ "rd",
      TRUE ~ "th"
    ))
  }

  df <- finish_odds |>
    filter(season == enter_season)
  shiny::validate(shiny::need(nrow(df) > 0, "No standings for this season."))

  df <- df |>
    mutate(average_finish = round(sum(finish * probability) / sum(probability), 1), .by = team) |>
    mutate(finish = factor(ordinal(finish), ordinal(sort(unique(finish))))) |>
    pivot_wider(names_from = finish, values_from = probability) |>
    arrange(average_finish) |>
    select(-season) |>
    rename(Team = team, `Avg Finish` = average_finish)

  finishes <- setdiff(names(df), c("Team", "Avg Finish"))
  cuts <- c(1, 5, 10, 15, 20, 30, 40, 55, 70)
  ramp <- c(
    "#ffffff", "#cde2fb", "#b7d3f6", "#9ec5f4", "#86b6ef",
    "#6da7ec", "#5598e7", "#3987e5", "#2a78d6", "#1c5cab"
  )

  dt(df, paging = FALSE, percent = finishes) |>
    formatStyle(
      finishes,
      backgroundColor = styleInterval(cuts, ramp),
      color = styleInterval(55, c("#212529", "#ffffff")),
      textAlign = "center"
    )
}

# Team Rankings: total future assets ------------------------------------------------

# each team's future value today as a horizontal bar, stacked by position and picks in
# the Fantasy Teams colors (a thin white gap between pieces), teams sorted by total with
# the total at the end of each bar. Kickers and defenses have no future value.
plot_future_assets <- function(grab_team_assets_df) {
  df <- grab_team_assets_df |>
    mutate(
      asset = case_when(
        str_detect(name, "Draft Pick") ~ "Picks",
        position %in% names(asset_colors) ~ position
      )
    ) |>
    filter(!is.na(asset)) |>
    summarize(value = sum(future_value), .by = c(roster_id, asset)) |>
    left_join(users |> select(roster_id, team = display_name), by = join_by(roster_id)) |>
    mutate(total = sum(value), .by = team) |>
    mutate(
      team = fct_reorder(team, total),
      asset = factor(asset, names(asset_colors)),
      text = str_c(team, "<br>", asset, ": ", round(value), "<br>Total: ", round(total))
    )
  totals <- df |> distinct(team, total)

  p <- ggplot(df, aes(x = team, y = value, fill = asset, text = text)) +
    geom_col(position = position_stack(reverse = TRUE), color = "white", linewidth = .4, width = .75) +
    geom_text(
      data = totals,
      aes(x = team, y = total, label = round(total)),
      inherit.aes = FALSE,
      hjust = -.15,
      size = 3,
      color = "#52514e"
    ) +
    scale_fill_manual(values = asset_colors) +
    scale_y_continuous(expand = expansion(mult = c(0, .12))) +
    coord_flip() +
    labs(x = NULL, y = "Future value", fill = NULL) +
    theme(panel.grid.major.y = element_blank(), panel.grid.minor = element_blank())

  chart <- as_plotly(p, tooltip = "text") |>
    plotly::layout(legend = list(orientation = "h", x = 0, y = 1.08)) |>
    plotly::plotly_build()
  # totals just past the end of each bar (plotly centers text on its point otherwise)
  chart$x$data <- map(chart$x$data, \(trace) {
    if (identical(trace$mode, "text")) {
      trace$textposition <- "middle right"
      trace$hoverinfo <- "skip"
    }
    trace
  })
  chart
}

# Modeling: the future value models' fits ---------------------------------------------

# one legend entry per position for faceted charts: ggplotly makes an entry for every
# panel's shading and line, so the shading is left out and each position's line is listed
# once (clicking it still hides that position in every panel)
facet_position_legend <- function(chart) {
  chart <- plotly::plotly_build(chart)
  seen <- character()
  chart$x$data <- map(chart$x$data, \(trace) {
    position <- str_extract(trace$name %||% "", "QB|RB|WR|TE")
    if (is.na(position)) {
      return(trace)
    }
    trace$legendgroup <- position
    if (!is.null(trace$fill) && trace$fill != "none") {
      trace$showlegend <- FALSE
      trace$hoverinfo <- "skip"
    } else {
      trace$name <- position
      trace$showlegend <- !position %in% seen
      seen <<- c(seen, position)
    }
    trace
  })
  chart
}

# projected season value added by preseason KeepTradeCut value, one panel per age, colored
# by position (the Fantasy Teams colors); shading is the 80% credible region
plot_sva_fit <- function(toy_tva_plot_data) {
  df <- toy_tva_plot_data |>
    mutate(
      position = factor(position, c("QB", "RB", "WR", "TE")),
      text = str_c(
        position, ", age ", age, "<br>KeepTradeCut: ", round(historical_value),
        "<br>Median value added: ", round(median_tva, 1),
        "<br>80% interval: ", round(q10, 1), " to ", round(q90, 1)
      )
    )

  p <- ggplot(df, aes(x = historical_value)) +
    geom_ribbon(aes(ymin = q10, ymax = q90, fill = position), alpha = .15) +
    geom_line(aes(y = median_tva, color = position, text = text, group = position)) +
    facet_wrap(~age, nrow = 3, labeller = labeller(age = \(a) str_c("Age ", a))) +
    scale_color_manual(values = asset_colors) +
    scale_fill_manual(values = asset_colors, guide = "none") +
    labs(x = "Preseason KeepTradeCut", y = "Season value added", color = NULL) +
    theme(panel.grid.minor = element_blank())

  as_plotly(p, tooltip = "text") |>
    facet_position_legend()
}

# projected post-season KeepTradeCut value by season value added, for a player with a
# preseason value of 5,000, one panel per age; shading is the 80% credible region
plot_ktc_fit <- function(toy_ktc_plot_data) {
  df <- toy_ktc_plot_data |>
    mutate(
      position = factor(position, c("QB", "RB", "WR", "TE")),
      text = str_c(
        position, ", age ", age, "<br>Season value added: ", round(tva_adj),
        "<br>Median KeepTradeCut: ", round(median_ktc),
        "<br>80% interval: ", round(q10), " to ", round(q90)
      )
    )

  p <- ggplot(df, aes(x = tva_adj)) +
    geom_ribbon(aes(ymin = q10, ymax = q90, fill = position), alpha = .15) +
    geom_line(aes(y = median_ktc, color = position, text = text, group = position)) +
    facet_wrap(~age, nrow = 3, labeller = labeller(age = \(a) str_c("Age ", a))) +
    scale_color_manual(values = asset_colors) +
    scale_fill_manual(values = asset_colors, guide = "none") +
    coord_cartesian(ylim = c(0, 10000)) +
    labs(x = "Season value added", y = "Post-season KeepTradeCut", color = NULL) +
    theme(panel.grid.minor = element_blank())

  as_plotly(p, tooltip = "text") |>
    facet_position_legend()
}

# Best Available -------------------------------------------------------------------------
# players on no roster (best_available, Scripts/Best Available.R)

# the players in a position filter: QB, RB, WR, TE, FLEX (RB, WR, and TE), or All
best_available_players <- function(enter_position) {
  positions <- switch(
    enter_position,
    All = c("QB", "RB", "WR", "TE"),
    FLEX = c("RB", "WR", "TE"),
    enter_position
  )
  best_available |>
    filter(position %in% positions)
}

# the table, sorted by future value
best_available_table <- function(enter_position) {
  df <- best_available_players(enter_position)
  value_label <- str_c(first(best_available$value_label, default = "Rest of season"), " value")
  week <- first(best_available$projection_week, default = NA)
  projection_label <- if (is.na(week)) "Next week projection" else str_c("Week ", week, " projection")

  df |>
    arrange(desc(future_value)) |>
    transmute(
      Player = name,
      Position = position,
      Age = age,
      !!value_label := round(value, 1),
      !!projection_label := round(projection, 1),
      `Last 3 weeks` = round(recent_points, 1),
      `Future Value` = round(future_value, 1),
      `7-day change` = round(change_7, 1),
      `30-day change` = round(change_30, 1)
    ) |>
    dt(page = 15)
}

# rest-of-season (or next season's) value against future value, colored by position: the
# 40 best available by each, so players who help now sit to the right and those worth
# stashing at the top
plot_best_available <- function(enter_position, n_top = 40) {
  df <- best_available_players(enter_position)
  shiny::validate(shiny::need(nrow(df) > 0, "No available players at this position."))
  df <- df |>
    filter(
      min_rank(desc(value)) <= n_top | min_rank(desc(future_value)) <= n_top
    ) |>
    mutate(
      text = str_c(
        "<b>", name, "</b> (", position, ")<br>",
        value_label, " value: ", round(value, 1), "<br>",
        "Future value: ", round(future_value, 1)
      )
    )
  value_label <- first(df$value_label)

  chart <- plotly::plot_ly()
  for (pos in intersect(names(asset_colors), unique(df$position))) {
    chart <- chart |>
      plotly::add_trace(
        data = filter(df, position == pos),
        x = ~value,
        y = ~future_value,
        name = pos,
        type = "scatter",
        mode = "markers",
        marker = list(color = asset_colors[[pos]], size = 9, opacity = 0.85),
        text = ~text,
        hovertemplate = "%{text}<extra></extra>"
      )
  }

  chart |>
    plotly::layout(
      font = list(family = font_stack),
      hovermode = "closest",
      xaxis = list(title = str_c(str_to_title(value_label), " Value Added") |> str_replace(" Of ", " of "), gridcolor = "#ebebeb", zeroline = FALSE),
      yaxis = list(title = "Future Value", gridcolor = "#ebebeb", zeroline = FALSE),
      legend = list(orientation = "h", y = -0.15)
    )
}

# Activity Rating -------------------------------------------------------------------------
# how actively each team is managed (activity_weekly and activity_penalties, Scripts/
# Activity Rating.R)

# a season's standings, every column a weekly average: the score, the rolling average after
# the season's last week (the last 14 weekly scores, across seasons), and the pieces of the
# score
activity_standings_table <- function(enter_season) {
  activity_weekly |>
    filter(season == enter_season) |>
    arrange(week) |>
    summarize(
      Score = mean(weekly_score),
      `Rolling Average` = last(rolling_average),
      Efficiency = mean(efficiency),
      `Empty Roster Spots` = mean(ers),
      `Questionable Benchings` = mean(qb),
      `Outcome Determined` = mean(odn),
      Trades = mean(trades),
      Waivers = mean(waivers),
      Bids = mean(bids),
      .by = team
    ) |>
    arrange(desc(Score)) |>
    rename(Team = team) |>
    mutate(
      across(c(Score, `Rolling Average`, Efficiency), \(x) round(x, 1)),
      across(c(`Empty Roster Spots`:Bids), \(x) round(x, 2))
    ) |>
    dt(page = 12, paging = FALSE)
}

# every team's rolling average (its last 14 weekly scores) after each regular-season week,
# across seasons, with dashed lines at each season's start. With a team to highlight, the
# others are gray (team_lines()).
plot_activity_rolling <- function(highlight = NULL) {
  weeks <- activity_weekly |>
    distinct(season, week) |>
    arrange(season, week) |>
    mutate(index = row_number())
  df <- activity_weekly |>
    inner_join(weeks, by = join_by(season, week)) |>
    mutate(
      text = str_c(
        team, "<br>", season, " week ", week, "<br>Rolling average: ", round(rolling_average, 1),
        "<br>That week: ", round(weekly_score, 1)
      )
    )
  season_starts <- weeks |>
    filter(week == min(week), .by = season)

  p <- df |>
    ggplot(aes(x = index, y = rolling_average, color = team, group = team, text = text)) +
    geom_vline(
      data = season_starts,
      aes(xintercept = index),
      linetype = "dashed",
      color = "grey70"
    ) +
    team_lines(df, highlight) +
    scale_x_continuous(breaks = season_starts$index, labels = season_starts$season) +
    labs(x = "", y = "Rolling Average") +
    theme(legend.position = "none", panel.grid.minor = element_blank())

  as_plotly(p, tooltip = "text")
}

# a season's weekly scores, team by week, shaded from red (below 0) to green
activity_weekly_grid <- function(enter_season) {
  df <- activity_weekly |>
    filter(season == enter_season) |>
    mutate(weekly_score = round(weekly_score, 1)) |>
    select(Team = team, week, weekly_score) |>
    arrange(week) |>
    pivot_wider(names_from = week, names_prefix = "Week ", values_from = weekly_score) |>
    arrange(Team)
  week_cols <- setdiff(names(df), "Team")
  dt(df, page = 12, paging = FALSE) |>
    formatStyle(
      week_cols,
      backgroundColor = styleInterval(
        c(0, 5, 8, 10, 15),
        c("#f4c7c3", "#fbe3c8", "#fff7d6", "#e6f4ea", "#c8e6c9", "#a5d6a7")
      )
    )
}

# a season's penalties, for one team or all, most recent first
activity_penalty_table <- function(enter_season, enter_team = "All teams") {
  df <- activity_penalties |>
    filter(season == enter_season, enter_team == "All teams" | team == enter_team)
  df |>
    transmute(
      Week = week,
      Team = team,
      Penalty = if_else(penalty == "ERS", "Empty roster spot", "Questionable benching"),
      Slot = slot,
      Started = started,
      `Started Proj.` = round(started_projection, 1),
      `Started Pts.` = round(started_points, 1),
      Reason = reason,
      `Bench Option` = bench,
      `Bench Proj.` = round(bench_projection, 1),
      `Bench Pts.` = round(bench_points, 1),
      `Decided Game` = if_else(decided, "Yes", "")
    ) |>
    dt(page = 15)
}

# Grade filters ------------------------------------------------------------------------

# Trade Grades' table: every trade's winner (lopsided_trades), or with teams selected, the
# trades that include them all, from the side of the team selected first (team_trades, best
# to worst). With two teams, trade_details is only the date
trades_with <- function(teams) {
  if (length(teams) == 0) {
    return(lopsided_trades)
  }
  trades <- team_trades |>
    filter(all(teams %in% team_name), .by = trade_id) |>
    filter(team_name == teams[1]) |>
    select(-team_name)
  if (length(teams) == 2) {
    trades <- trades |>
      mutate(trade_details = str_extract(trade_details, "^\\d+ W\\d+"))
  }
  trades |>
    # two Position columns: the trailing space keeps their names different
    rename(`position ` = given_position)
}

# Transaction Grades' table: every transaction, or one team's
transactions_of <- function(enter_team) {
  top_transactions |>
    filter(enter_team == "All teams" | team_name == enter_team)
}
