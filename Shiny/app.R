# Shiny App

# doesn't work for current version of R, so I backed up to 4.4.2

library("shiny")
library("bs4Dash")
library("fresh")
library("DT")

print("App starting...") # for logs

# the app's files live in the Shiny folder (the working directory when deployed; found
# with here() when run locally)
app_dir <- if (interactive()) here::here("Shiny") else "."
source(file.path(app_dir, "app_call_data.R"))
print("Loaded functions") # for logs

# Define UI
# bs4Dash (AdminLTE 3 / Bootstrap 4) with a fresh theme; thematic matches the ggplot
# charts to the page (see thematic_shiny() at the bottom). Boxes sit side by side on wide
# screens and stack into one column on phones.

app_theme <- create_theme(
  bs4dash_status(
    primary = "#00a65a",
    success = "#00a65a",
    info = "#2a78d6",
    warning = "#eda100",
    danger = "#e34948"
  ),
  bs4dash_layout(main_bg = "#f4f6f9"),
  bs4dash_sidebar_dark(
    bg = "#222d32",
    color = "#c2c7d0",
    hover_color = "#ffffff"
  )
)

# a page section: a card with a title (text or a uiOutput)
panel <- function(..., title = NULL, width = 12) {
  box(
    ...,
    title = title,
    width = width,
    status = "success",
    solidHeader = FALSE,
    collapsible = FALSE
  )
}

# Home page pieces ----------------------------------------------------------------
# A tile or card opens a page when clicked (see the script in the page head): a.tab-link
# opens the tab named in data-id, a.player-link a player's page, a.trade-link a trade's
# breakdown on Trade Grades.

# a headline tile at the top of the home page
home_tile <- function(label, value, detail, link_class, id) {
  a(
    class = str_c("stat-tile home-tile ", link_class),
    href = "#",
    `data-id` = id,
    div(class = "stat-label", label),
    div(class = "stat-value", value),
    div(class = "stat-detail", detail)
  )
}

# one tab in Explore the League: its icon and name, with a description beneath
explore_card <- function(tab, title, icon_name, description) {
  a(
    class = "explore-card tab-link",
    href = "#",
    `data-id` = tab,
    div(class = "explore-icon", icon(icon_name)),
    div(class = "explore-title", title),
    div(class = "explore-text", description)
  )
}

# one group of tabs (a row of cards), named as in the sidebar
explore_row <- function(group, icon_name, tagline, ...) {
  div(
    class = "explore-row",
    h4(icon(icon_name), group),
    p(class = "explore-tagline", tagline),
    div(class = "explore-grid", ...)
  )
}

pct <- function(x) str_c(round(x), "%")

# second and third place for a headline tile, one per line
runners_up <- function(teams, values) {
  lines <- str_c(2:3, ". ", teams[2:3], " ", values[2:3])
  tagList(lines[1], tags$br(), lines[2])
}

# Current Matchups pieces ---------------------------------------------------------

# a percent on a matchup card: a dash when no simulation had the result, and odds that
# round to 0 or 100 but aren't are shown as <1% or >99%
pct_or_dash <- function(x) {
  case_when(
    is.na(x) ~ "–",
    x > 0 & x < 1 ~ "<1%",
    x > 99 & x < 100 ~ ">99%",
    .default = pct(x)
  )
}

# a team name that opens its Fantasy Teams page (see the script in the page head)
team_link <- function(team) {
  tags$a(class = "team-link", href = "#", `data-id` = team, team)
}

# one game (its two rows of current_matchups): in the playoffs its round, then each team's
# chance to win (the blend of the Future Standings model and Elo: the numbers and the bar,
# in the teams' colors) and its championship odds, playoff odds (regular season only), and
# expected draft pick with a win, now, and with a loss
matchup_card <- function(game) {
  ta <- game[game$side == "a", ]
  tb <- game[game$side == "b", ]
  colors <- team_colors()
  # a heading row, then a row per team: what (playoffs, champion, or pick) with a win, now,
  # and with a loss
  odds_rows <- function(heading, what, fmt) {
    tagList(
      tags$tr(class = "matchup-odds-heading", tags$th(colspan = 4, heading)),
      map(list(ta, tb), \(t) {
        tags$tr(
          tags$td(team_link(t$team)),
          tags$td(fmt(t[[str_c(what, "_win")]])),
          tags$td(fmt(t[[str_c(what, "_now")]])),
          tags$td(fmt(t[[str_c(what, "_loss")]]))
        )
      })
    )
  }
  pick_or_dash <- function(x) {
    if_else(is.na(x), "–", format(round(x, 1), nsmall = 1))
  }

  div(
    class = "matchup-card",
    if (!is.na(ta$round)) div(class = "matchup-round", ta$round),
    div(
      class = "matchup-teams",
      div(team_link(ta$team), span(class = "matchup-pct", pct(ta$win))),
      div(span(class = "matchup-pct", pct(tb$win)), team_link(tb$team))
    ),
    div(
      class = "matchup-bar",
      div(
        style = str_c(
          "width: ",
          ta$win,
          "%; background: ",
          colors[[ta$team]],
          ";"
        )
      ),
      div(style = str_c("flex: 1; background: ", colors[[tb$team]], ";"))
    ),
    tags$table(
      class = "matchup-odds",
      tags$thead(tags$tr(
        tags$th(),
        tags$th("With a win"),
        tags$th("Now"),
        tags$th("With a loss")
      )),
      tags$tbody(
        odds_rows("Championship odds", "champion", pct_or_dash),
        # the playoff field is set once the playoffs start
        if (is.na(ta$round)) odds_rows("Playoff odds", "playoffs", pct_or_dash),
        odds_rows("Expected draft slot", "pick", pick_or_dash)
      )
    )
  )
}

# a game's Playoff Machine pick: either team, or undecided
whatif_picker <- function(game) {
  div(
    class = "whatif-game",
    radioButtons(
      inputId = str_c("whatif_", game$game[1]),
      label = NULL,
      choiceNames = list(
        game$team[game$side == "a"],
        "Undecided",
        game$team[game$side == "b"]
      ),
      choiceValues = list("a", "either", "b"),
      selected = "either",
      inline = TRUE
    )
  )
}

# Current Matchups: whether this week is a playoff week (its games have rounds), and the
# games the Playoff Machine offers, those that count (in the playoffs, the winners bracket
# games but the 3rd and 5th place games; see Scripts/Current Matchups.R)
matchups_playoffs <- any(!is.na(current_matchups$round))
whatif_games <- unique(current_matchups$game[current_matchups$counts %||% TRUE])

ui <- dashboardPage(
  title = "Baylor Seniors Dynasty League",
  freshTheme = app_theme,
  dark = NULL,
  help = NULL,
  scrollToTop = TRUE,
  dashboardHeader(
    title = dashboardBrand(title = "Baylor Seniors", color = "success"),
    status = "success",
    skin = "dark"
  ),
  dashboardSidebar(
    skin = "dark",
    status = "success",
    elevation = 3,
    sidebarMenu(
      id = "sidebar",
      menuItem("Home", tabName = "home", icon = icon("house")),

      menuItem(
        "Lookup",
        icon = icon("magnifying-glass"),
        startExpanded = TRUE,
        menuSubItem("Individual Players", tabName = "players"),
        menuSubItem("Fantasy Teams", tabName = "teams"),
        menuSubItem("Team Rankings", tabName = "team_rankings"),
        menuSubItem("Activity Rating", tabName = "activity"),
        menuSubItem("Current Matchups", tabName = "current_matchups"),
        menuSubItem("Best Available", tabName = "best_available")
      ),

      menuItem(
        "Retrospective",
        icon = icon("clock-rotate-left"),
        menuSubItem("Draft Grades", tabName = "draft"),
        menuSubItem("Transaction Grades", tabName = "transaction"),
        menuSubItem("Trade Grades", tabName = "trade")
      ),

      menuItem(
        "Projections",
        icon = icon("arrow-trend-up"),
        menuSubItem("Trade Machine", tabName = "trade_machine"),
        menuSubItem("Future Standings", tabName = "future_standings"),
        menuSubItem("Player Rankings", tabName = "rankings")
      ),

      menuItem(
        "Archives",
        icon = icon("box-archive"),
        menuSubItem("Matchups", tabName = "matchups"),
        menuSubItem("History", tabName = "history")
      ),

      menuItem("Modeling", tabName = "modeling", icon = icon("chart-simple"))
    )
  ),
  dashboardBody(
    # titles that come from the server (uiOutput) sit inside the card titles
    tags$head(
      tags$style(HTML(
        "
        .card-title h3 { font-size: 1.1rem; margin: 0; }

        /* stat tiles (team bio, trade verdict) */
        .stat-grid {
          display: grid;
          grid-template-columns: repeat(auto-fit, minmax(150px, 1fr));
          gap: 0.75rem;
          margin-top: 0.5rem;
        }
        .stat-grid.four { grid-template-columns: repeat(4, minmax(0, 1fr)); }
        @media (max-width: 768px) {
          .stat-grid.four { grid-template-columns: repeat(2, minmax(0, 1fr)); }
        }
        .stat-tile {
          background: #ffffff;
          border: 1px solid #e3e6ea;
          border-left: 4px solid #00a65a;
          border-radius: 0.35rem;
          padding: 0.6rem 0.8rem;
        }
        .stat-tile.muted { border-left-color: #c3c2b7; }
        .stat-label {
          font-size: 0.75rem;
          letter-spacing: 0.04em;
          text-transform: uppercase;
          color: #6c757d;
        }
        .stat-value { font-size: 1.5rem; font-weight: 600; line-height: 1.3; color: #212529; }
        .stat-detail { font-size: 0.85rem; color: #6c757d; }
        .stat-note { font-size: 0.85rem; color: #6c757d; margin: 0.6rem 0 0; }
        .stat-tile.large .stat-value { font-size: 2rem; }

        /* player and team names in tables */
        a.player-link, a.team-link { color: #1c5fae; }
        a.player-link:hover, a.team-link:hover { text-decoration: underline; }

        /* home page: headline tiles and Explore the League */
        .home-tiles {
          display: grid;
          grid-template-columns: repeat(3, minmax(0, 1fr));
          gap: 0.75rem;
          margin: 0.75rem 0 1.5rem;
        }
        @media (max-width: 768px) {
          .home-tiles { grid-template-columns: repeat(2, minmax(0, 1fr)); }
        }
        a.stat-tile.home-tile, a.stat-tile.tile-link { display: block; color: inherit; text-decoration: none; }
        a.stat-tile.home-tile:hover, a.stat-tile.tile-link:hover { border-color: #00a65a; box-shadow: 0 2px 6px rgba(0, 0, 0, 0.08); }
        .home-tile .stat-value { font-size: 1.25rem; overflow-wrap: anywhere; }
        .explore-row { margin-bottom: 1.25rem; }
        .explore-row h4 { margin: 0.75rem 0 0.1rem; }
        .explore-row h4 .fa, .explore-row h4 .fas { color: #00a65a; margin-right: 0.4rem; }
        .explore-tagline { color: #6c757d; margin-bottom: 0.5rem; }
        .explore-grid {
          display: grid;
          grid-template-columns: repeat(auto-fit, minmax(220px, 1fr));
          gap: 0.75rem;
        }
        @media (max-width: 768px) {
          .explore-grid { grid-template-columns: minmax(0, 1fr); }
        }
        a.explore-card {
          display: block;
          background: #ffffff;
          border: 1px solid #e3e6ea;
          border-radius: 0.35rem;
          padding: 0.9rem 1rem;
          text-align: center;
          color: inherit;
          text-decoration: none;
        }
        a.explore-card:hover { border-color: #00a65a; box-shadow: 0 2px 6px rgba(0, 0, 0, 0.08); }
        .explore-icon {
          width: 3rem;
          height: 3rem;
          margin: 0 auto 0.5rem;
          border-radius: 50%;
          background: #e6f6ee;
          color: #00a65a;
          font-size: 1.3rem;
          display: flex;
          align-items: center;
          justify-content: center;
        }
        .explore-title { font-weight: 600; color: #212529; }

        /* Current Matchups: game cards and Playoff Machine picks */
        .matchup-grid {
          display: grid;
          grid-template-columns: repeat(auto-fit, minmax(min(320px, 100%), 1fr));
          gap: 0.75rem;
        }
        .matchup-card {
          background: #ffffff;
          border: 1px solid #e3e6ea;
          border-radius: 0.35rem;
          padding: 0.75rem 0.9rem;
        }
        .matchup-teams {
          display: flex;
          justify-content: space-between;
          align-items: baseline;
          gap: 0.5rem;
          font-weight: 600;
        }
        .matchup-teams > div { display: flex; align-items: baseline; min-width: 0; }
        .matchup-teams a {
          overflow: hidden;
          text-overflow: ellipsis;
          white-space: nowrap;
        }
        .matchup-pct { font-size: 1.25rem; margin: 0 0.4rem; color: #212529; }
        .matchup-bar {
          display: flex;
          gap: 2px;
          height: 8px;
          border-radius: 4px;
          overflow: hidden;
          margin: 0.35rem 0 0.6rem;
        }
        .matchup-round { font-size: 0.8rem; font-weight: 600; text-transform: uppercase; letter-spacing: 0.04em; color: #00a65a; margin-bottom: 0.35rem; }
        table.matchup-odds { width: 100%; font-size: 0.85rem; }
        table.matchup-odds th { font-weight: 600; color: #6c757d; text-align: right; }
        table.matchup-odds td { text-align: right; padding-top: 0.15rem; }
        table.matchup-odds tr.matchup-odds-heading th { color: #343a40; padding-top: 0.45rem; }
        table.matchup-odds th:first-child, table.matchup-odds td:first-child { text-align: left; }
        .whatif-grid {
          display: grid;
          grid-template-columns: repeat(auto-fit, minmax(min(390px, 100%), 1fr));
          gap: 0.5rem 0.75rem;
          margin-bottom: 0.75rem;
        }
        .whatif-game {
          background: #ffffff;
          border: 1px solid #e3e6ea;
          border-radius: 0.35rem;
          padding: 0.4rem 0.7rem 0;
        }
        .whatif-game .form-group { margin-bottom: 0.4rem; }
        .explore-text { font-size: 0.9rem; color: #6c757d; }
        "
      )),
      # a click on a player or team name opens that player's or team's page, and a home
      # page tile or card opens its page (app.R server: goto_player, goto_team, goto_tab,
      # goto_trade)
      tags$script(HTML(
        "
        // realign table headers when a page or the sidebar is shown (tables drawn while
        // hidden measure their columns wrong)
        $(document).on('shown.bs.tab collapsed.lte.pushmenu shown.lte.pushmenu', function() {
          // DataTables loads with the first table, so it may not exist yet
          if ($.fn.dataTable) $.fn.dataTable.tables({visible: true, api: true}).columns.adjust();
        });
        // an output in a .keep-height box keeps its height while it redraws, so the page
        // doesn't shrink for a moment and scroll up (the Playoff Machine grid)
        $(document).on('shiny:recalculating', '.keep-height .shiny-bound-output', function() {
          var box = this.parentElement;
          clearTimeout(box.keepTimer);
          if (!box.style.minHeight) box.style.minHeight = box.offsetHeight + 'px';
        });
        $(document).on('shiny:value', '.keep-height .shiny-bound-output', function() {
          var box = this.parentElement;
          clearTimeout(box.keepTimer);
          box.keepTimer = setTimeout(function() { box.style.minHeight = ''; }, 1000);
        });
        $(document).on('init.dt', function(e, settings) {
          setTimeout(function() { new $.fn.dataTable.Api(settings).columns.adjust(); }, 0);
        });
        $(document).on('click', 'a.player-link, a.team-link, a.tab-link, a.trade-link', function(e) {
          e.preventDefault();
          var link = $(this);
          var input = link.hasClass('player-link') ? 'goto_player' :
            link.hasClass('team-link') ? 'goto_team' :
            link.hasClass('tab-link') ? 'goto_tab' : 'goto_trade';
          Shiny.setInputValue(input, String(link.data('id')), {priority: 'event'});
          window.scrollTo(0, 0);
        });
        // a Fantasy Teams tile opens its page and scrolls to the section behind it
        // (app.R server: goto_tile, tile_links)
        $(document).on('click', 'a.tile-link', function(e) {
          e.preventDefault();
          Shiny.setInputValue('goto_tile', String($(this).data('id')), {priority: 'event'});
        });
        $(function() {
          Shiny.addCustomMessageHandler('scroll_to', function(id) {
            var scroll = function() {
              var section = $('#' + id).closest('.card');
              if (section.length) section[0].scrollIntoView({behavior: 'smooth', block: 'start'});
            };
            // after the tab is shown, and again as its tables and charts draw (they draw
            // when the tab is shown, which moves the sections down)
            [350, 1000, 1800].forEach(function(ms) { setTimeout(scroll, ms); });
          });
        });
        "
      ))
    ),
    tabItems(
      tabItem(
        # Home Tab
        tabName = "home",
        h2("Fantasy Football Dynasty League"),
        p(em(str_c("Data updated ", data_updated_label, "."))),
        div(
          class = "home-tiles",
          if (nrow(home_champion) > 0) {
            home_tile(
              str_c(home_champion$season[1], " Championship Odds"),
              str_c(
                "1. ",
                home_champion$team[1],
                " ",
                pct(home_champion$perc[1])
              ),
              runners_up(home_champion$team, pct(home_champion$perc)),
              "tab-link",
              "future_standings"
            )
          },
          # this week's game with the most at stake (championship odds, playoff odds, and
          # draft pick value; Current Matchups.R), and each team's chance to win
          if (nrow(home_matchup) > 0) {
            home_tile(
              if (is.na(home_matchup$round[1])) {
                "Matchup of the Week"
              } else {
                str_c("Playoffs: ", home_matchup$round[1])
              },
              str_c(home_matchup$team[1], " vs. ", home_matchup$team[2]),
              tagList(
                str_c(
                  home_matchup$team[1],
                  " ",
                  pct(home_matchup$win[1])
                ),
                tags$br(),
                str_c(home_matchup$team[2], " ", pct(home_matchup$win[2]))
              ),
              "tab-link",
              "current_matchups"
            )
          },
          if (nrow(home_elo) > 0) {
            home_tile(
              "Top Elo Teams",
              str_c("1. ", home_elo$team[1], " ", round(home_elo$elo[1])),
              runners_up(home_elo$team, round(home_elo$elo)),
              "tab-link",
              "team_rankings"
            )
          },
          if (nrow(home_trade) > 0) {
            home_tile(
              "Latest Trade",
              str_c(
                home_trade$team_name[1],
                " ",
                if_else(home_trade$total_value[1] >= 0, "+", ""),
                round(home_trade$total_value[1])
              ),
              str_c("winning the ", home_trade$trade_details[1], " so far"),
              "trade-link",
              home_trade$trade_id[1]
            )
          },
          if (nrow(home_player) > 0) {
            home_tile(
              "Most Valuable Player",
              home_player$name[1],
              str_c(
                "future value ",
                round(home_player$future_value[1]),
                if_else(
                  is.na(home_player$team[1]),
                  "",
                  str_c("; ", home_player$team[1])
                )
              ),
              "player-link",
              home_player$player_id[1]
            )
          },
          home_tile(
            "Trade Machine",
            "Build a Trade",
            str_c(
              "weigh any deal's future and ",
              str_to_lower(upcoming_season_label),
              " value"
            ),
            "tab-link",
            "trade_machine"
          )
        ),
        h3("Explore the League"),
        explore_row(
          "Lookup",
          "magnifying-glass",
          "One player, one roster, this week's games, or the whole league at a glance.",
          explore_card(
            "players",
            "Individual Players",
            "user",
            "A player's value added to date alongside his projected value going forward."
          ),
          explore_card(
            "teams",
            "Fantasy Teams",
            "people-group",
            "A roster's record, assets, and future value by position."
          ),
          explore_card(
            "team_rankings",
            "Team Rankings",
            "ranking-star",
            "The league ordered by Elo rating and by the total future value of each team's assets."
          ),
          explore_card(
            "activity",
            "Activity Rating",
            "list-check",
            "Scoring each manager's activity - per Noah Gernenz's formula."
          ),
          explore_card(
            "current_matchups",
            "Current Matchups",
            "calendar-week",
            "Each team's win probability and the consequences of a win or loss."
          ),
          explore_card(
            "best_available",
            "Best Available",
            "user-check",
            "The best unrostered players, for the rest of this season and for the long run."
          )
        ),
        explore_row(
          "Retrospective",
          "clock-rotate-left",
          "Present-day value assigned to completed decisions. This is useful for identifying championship patterns.",
          explore_card(
            "draft",
            "Draft Grades",
            "clipboard-list",
            "Every startup and rookie pick graded against the value expected at its slot."
          ),
          explore_card(
            "transaction",
            "Transaction Grades",
            "user-plus",
            "Waiver and free agent moves graded by the value gained and lost."
          ),
          explore_card(
            "trade",
            "Trade Grades",
            "right-left",
            "Every trade graded by the value each team has gained or lost."
          )
        ),
        explore_row(
          "Projections",
          "arrow-trend-up",
          "Forecasts of future output and results. Start here if you're weighing a move.",
          explore_card(
            "trade_machine",
            "Trade Machine",
            "scale-balanced",
            "Compare the future and current season value of any trade."
          ),
          explore_card(
            "future_standings",
            "Future Standings",
            "trophy",
            "Each team's odds of a championship, playoffs, a bye, and the first pick."
          ),
          explore_card(
            "rankings",
            "Player Rankings",
            "list-ol",
            "Players ranked by future value, with comparisons to similar players."
          )
        ),
        explore_row(
          "Archives",
          "box-archive",
          "Past results, so managers can recall their exploits.",
          explore_card(
            "matchups",
            "Matchups",
            "football",
            "Each team's historical record against every opponent."
          ),
          explore_card(
            "history",
            "History",
            "landmark",
            "Championships, playoff appearances, and league records."
          )
        ),
        p(
          "Hello! This site hosts results and analysis for the Baylor Seniors Fantasy Football Superflex Dynasty League. The analysis
        is built on the",
          strong("value added"),
          "metric, a measure of what a player actually contributes to the fantasy team that starts him. I model future player value and organize the data in a way
        that I hope is genuinely useful for the league's twelve managers. Treat this as a supplement to Sleeper and popular player valuation sites like",
          a(
            "KeepTradeCut",
            href = "https://keeptradecut.com/dynasty-rankings",
            target = "_blank"
          ),
          "and",
          a(
            "Dynasty Daddy.",
            href = "https://dynasty-daddy.com",
            target = "_blank"
          ),
          "Several of my models lean on these ratings. Even so, you'll find insights unique to this website, and I take
          full credit for any success or newfound knowledge they produce. :)"
        ),
        h3("How does this all work?"),
        h4("Value Added"),
        p(
          "A player's",
          strong("value added"),
          "is the difference between his fantasy output and the output of a replacement-level player at the same position.
          Only players in the starting lineup accumulate value added. That means the same player can be worth more
          in this league than in another. This is intentional. A player's value is relative to the roster on which he resides. A team with two quality quarterbacks
          needs a third less than a team with one."
        ),
        p(
          "A player's replacement is the substitute his team would have started instead. This is the team's best
          bench player at that position or the average output of the top three projected free agents.
          I average this replacement output across all twelve teams, and blend that week's level (70%)
          with the season-to-date average (30%) to stabilize the estimate."
        ),
        p(
          "A player's value added can change drastically depending on the player's position and the team's composition. For example, a user starts
         three RBs in one particular week, so their replacement level output is the top bench or free agent FLEX player.
         However, the following week, the user starts only two RBs, so the RB's replacement level output is the top bench
         or free agent RB. This adjustment impacts a player's value added, just like it impacts a player's value to his fantasy owner.
          This dynamic rating system adjusts player's value to the fantasy team's composition."
        ),
        h4("Future Value"),
        p(
          "A player's ",
          strong("future value"),
          "is his expected value added in the seasons to come. I model a player's future value as a function of his position, age, and current KeepTradeCut value,
          using a Bayesian additive regression tree to predict player value added in each future year. The full details live in the",
          strong("Modeling"),
          "tab and on my",
          a(
            "GitHub.",
            href = "https://github.com/CalebSkinner1/FantasyDynasty",
            target = "_blank"
          ),
          "The model generates samples from those future years which simulate a player's career from end to end.
          I set all negative value added predictions to zero, because the player would be benched, and sum
          over the next eight years to obtain a player's future value. Following standard practice
          in finance and economics, I discount each successive year by 5%."
        ),
        h4("Other Models"),
        p(
          "The simulations of players' entire careers open the door for other models and insights.
        Combining realized value with future value estimates what rookie draft picks are worth, which
        in turn permits draft, trade, and transaction grades.
        Altogether, these grades and valuations give inventory of a team's assets and produce championship odds for the next three seasons.
        There's plenty left to build, and we're just getting started."
        ),
        h4("A Disclaimer"),
        p(
          "The future value models are trained on only two years of data, so they may struggle to anticipate career-altering
          turns that football produces constantly. The practical effect is that they understate volatility and, in turn,
          may underestimate the risk of young unproven players.
          I expect real improvement as seasons accumulate and the full arc of a career may be modeled."
        )
      ),

      tabItem(
        # Page 1 Tab
        tabName = "players",
        h2("Individual Players"),
        fluidRow(
          panel(
            width = 9,
            title = "Player",
            p(
              "Select any player to see his value added to date and his projected value added in future seasons."
            ),
            selectizeInput(
              inputId = "player_name",
              label = "Select a Player",
              choices = player_choices,
              options = list(
                placeholder = "Start typing...",
                maxOptions = 5 # Limit the number of suggestions shown
              )
            ),
            uiOutput("player_bio")
          ),
          column(3, uiOutput("player_image"))
        ),
        fluidRow(
          panel(
            width = 7,
            title = "Projected Value Added",
            p(
              "The line is his expected value added each season, the average of his simulated outcomes with below-replacement
              seasons set to zero. The shaded regions are the 80% and 95% credible intervals. The current season combines value
              added so far with the projection for the rest of the season. Dots are seasons already played. Hover for
              the numbers."
            ),
            plotlyOutput("plot_future_value", height = "400px", width = "100%")
          ),
          panel(
            width = 5,
            title = "Future Value over Time",
            p(
              "Player's future value over time as his KeepTradeCut value varies, production accumulates, and age increases.
              Dashed lines mark team changes; hover over the marker at the top for details and click it to open the grade."
            ),
            plotlyOutput("player_value_over_time", height = "400px")
          )
        ),
        panel(
          title = uiOutput("tabulate_realized_value_title", inline = TRUE),
          p(
            "Enter a season to see the player's value added and fantasy points scored."
          ),
          selectizeInput(
            inputId = "player_season",
            label = "Select Seasons",
            choices = unique(season_value_added$season),
            multiple = TRUE, #enable multiple selections
            selected = max(season_value_added$season),
            options = list(
              placeholder = "Start typing...",
              maxOptions = length(unique(season_value_added$season)) # Limit the number of suggestions shown
            )
          ),
          DTOutput("tabulate_realized_value")
        ),
        panel(
          title = "Weekly Results",
          p(
            "Each bar is the player's fantasy points in a week. In weeks he started, the gray part is the replacement level
            and the blue part is his value added above it. A red bar fell short of replacement, which is marked by the dashed
            line. Hollow bars are bench weeks, and orange dots are his projection. Hover over a week for the numbers."
          ),
          plotlyOutput("weekly_results", height = "420px")
        )
      ),

      tabItem(
        # Page 2 Tab
        tabName = "teams",
        h2("Fantasy Teams"),
        fluidRow(
          panel(
            width = 9,
            title = "Team",
            p(
              "Select a user to view the team's top assets and acquisitions."
            ),
            selectizeInput(
              inputId = "team_name",
              label = "Select a Team",
              choices = users$display_name,
              selected = users$display_name[1],
              options = list(
                placeholder = "Start typing...",
                maxOptions = nrow(users) # Limit the number of suggestions shown
              )
            ),
            uiOutput("team_bio")
          ),
          column(3, uiOutput("image_ui"))
        ),
        fluidRow(
          panel(
            width = 6,
            title = uiOutput("team_assets_title", inline = TRUE),
            p("Top future assets on the team."),
            DTOutput("team_assets")
          ),
          panel(
            width = 6,
            title = uiOutput("position_outlook_title", inline = TRUE),
            p("Asset value by position."),
            DTOutput("position_outlook")
          )
        ),
        panel(
          title = uiOutput("team_value_time_title", inline = TRUE),
          p(
            "The team's future value on each date, by asset type. A new year of picks
            joins every team's assets when each rookie draft finishes, and future value falls through
            each season as it is realized. Hover over a dat for more information."
          ),
          plotlyOutput("team_value_time", height = "380px")
        ),
        fluidRow(
          panel(
            width = 6,
            title = uiOutput("team_contributors_title", inline = TRUE),
            selectizeInput(
              inputId = "team_season",
              label = "Select Seasons",
              choices = unique(season_value_added$season),
              multiple = TRUE, #enable multiple selections
              selected = max(season_value_added$season),
              options = list(
                placeholder = "Start typing...",
                maxOptions = length(unique(season_value_added$season)) # Limit the number of suggestions shown
              )
            ),
            p("Top contributors in this season."),
            DTOutput("team_contributors")
          ),
          panel(
            width = 6,
            title = uiOutput("team_contributors_weekly_title", inline = TRUE),
            selectizeInput(
              inputId = "team_week",
              label = "Select a Week",
              choices = NULL, # completed weeks of the selected season, set in the server
              options = list(
                placeholder = "Start typing...",
                maxOptions = 18 # Limit the number of suggestions shown
              )
            ),
            p(
              "Weekly starters. This defaults to the most recent week."
            ),
            DTOutput("team_contributors_weekly")
          )
        ),
        panel(
          title = uiOutput("team_realized_time_title", inline = TRUE),
          p(
            "The running total of realized value for the team's ten most valuable players in the
            seasons selected above. A player's line ends when he leaves the team. Hover over a line
            for the numbers, and click a name in the legend to hide it."
          ),
          plotlyOutput("team_realized_time", height = "420px")
        ),
        fluidRow(
          panel(
            width = 6,
            title = uiOutput("avenue_grades_title", inline = TRUE),
            p("Performance across acquisition avenues."),
            DTOutput("avenue_grades")
          ),
          panel(
            width = 6,
            title = uiOutput("team_composition_title", inline = TRUE),
            p(
              "Proportion of total value on roster acquired from various avenues."
            ),
            DTOutput("team_composition")
          )
        ),
        panel(
          title = "Acquisitions",
          selectizeInput(
            inputId = "team_avenue",
            label = "Select an Acquisition Avenue",
            choices = c(
              "rookie draft",
              "initial draft",
              "trade",
              "transaction",
              "All"
            ),
            # multiple = TRUE, #enable multiple selections
            options = list(
              placeholder = "Start typing...",
              maxOptions = 5 # Limit the number of suggestions shown
            )
          ),
          fluidRow(
            column(
              6,
              uiOutput("top_acquisitions_title"),
              p(
                "Filter by avenue to see top trade, draft pick, transaction, etc."
              ),
              DTOutput("top_acquisitions")
            ),
            column(
              6,
              uiOutput("worst_acquisitions_title"),
              p(
                "Filter by avenue to see worst trade, draft pick, transaction, etc."
              ),
              DTOutput("worst_acquisitions")
            )
          )
        )
      ),

      tabItem(
        # Page 3 Tab
        tabName = "draft",
        h2("Draft Grades"),
        panel(
          title = "Draft",
          p(
            "Select a draft to view the top picks and best overall drafts. Each pick is graded against the value
            expected from that draft slot. Rookie drafts use the rookie pick model, and the startup draft is
            graded against the league average. This provides a standard against which to compare drafts."
          ),
          selectizeInput(
            inputId = "draft_selection",
            label = "Select a Draft",
            choices = c(
              unique(picks_df$draft),
              "All"
            ),
            # multiple = TRUE, #enable multiple selections
            options = list(
              placeholder = "Start typing...",
              maxOptions = length(c(unique(picks_df$draft), "All")) # Limit the number of suggestions shown
            )
          )
        ),
        panel(
          title = uiOutput("draft_ranking_title", inline = TRUE),
          DTOutput("draft_ranking")
        ),
        panel(
          title = uiOutput("draft_grades_time_title", inline = TRUE),
          p(
            "Each team's draft grade (value over expected) on each date since the draft, graded the same
            way as the table above. Hover over a line for the numbers."
          ),
          selectizeInput(
            inputId = "draft_highlight",
            label = "Highlight a Team",
            choices = c("None" = "none", users$display_name),
            selected = "none"
          ),
          plotlyOutput("draft_grades_time", height = "400px")
        ),
        fluidRow(
          column(
            4,
            selectizeInput(
              inputId = "draft_team",
              label = "Select a Team",
              choices = c("All teams", users$display_name),
              selected = "All teams"
            )
          )
        ),
        fluidRow(
          panel(
            width = 6,
            title = uiOutput("best_picks_title", inline = TRUE),
            DTOutput("best_picks")
          ),
          panel(
            width = 6,
            title = uiOutput("worst_picks_title", inline = TRUE),
            DTOutput("worst_picks")
          )
        ),
        panel(
          title = "Rookie Pick Value",
          p(
            "Each point is a drafted rookie's total value added (realized value plus future value) by his draft position.
            The blue line is the model's median, and the shaded region is the 95% credible interval. Rookie picks are
            graded against the model's mean, which sits above the median because a few picks become stars. Hover over
            a point to see the player. The",
            strong("Modeling"),
            "tab explains the model."
          ),
          plotlyOutput("draft_fit_grades", height = "400px", width = "100%")
        )
      ),

      tabItem(
        # Page 4 Tab
        tabName = "transaction",
        h2("Transaction Grades"),
        panel(
          title = "Top Transactions",
          p(
            "The most successful transactions in league history. This is assessed now, not at the time of the transaction.
            A player's later value counts for the team that added him even if he leaves, and transactions that only
            dropped a player aren't listed."
          ),
          selectizeInput(
            inputId = "transaction_team",
            label = "Select a Team",
            choices = c("All teams", users$display_name),
            selected = "All teams"
          ),
          DTOutput("top_transaction"),
          p(
            "Click a transaction in the table above to see a full breakdown of the value gained and lost from added and dropped players."
          )
        ),
        fluidRow(
          panel(
            width = 6,
            title = uiOutput("individual_transaction_title", inline = TRUE),
            DTOutput("individual_transaction")
          ),
          panel(
            width = 6,
            title = "Grade over Time",
            p(
              "The value the transaction gained on each date since it went through: realized value from
              the transaction through that date plus future value that date. The dashed line marks the
              transaction."
            ),
            plotlyOutput("transaction_grade_time", height = "320px")
          )
        ),
        panel(
          title = "Transaction Winners",
          p("The total value gained or lost from all transactions."),
          DTOutput("transaction_winners")
        ),
        panel(
          title = "Transaction Winners over Time",
          p(
            "Each team's total value gained or lost from all its transactions on each date, graded the
            same way as the table above: realized value through that date plus future value that date."
          ),
          selectizeInput(
            inputId = "transaction_highlight",
            label = "Highlight a Team",
            choices = c("None" = "none", users$display_name),
            selected = "none"
          ),
          plotlyOutput("transaction_winners_time", height = "400px")
        )
      ),

      tabItem(
        # Page 5 Tab
        tabName = "trade",
        h2("Trade Grades"),
        panel(
          title = uiOutput("trade_lopsided_title", inline = TRUE),
          p(
            "Trade Grades are assessed now, not at the time of the trade.
            A player's value produced after the trade counts for the team that received him, even if he later leaves."
          ),
          selectizeInput(
            inputId = "trade_teams",
            label = "Select up to Two Teams",
            choices = users$display_name,
            multiple = TRUE,
            options = list(maxItems = 2, placeholder = "All teams")
          ),
          DTOutput("trade_lopsided"),
          p(
            "Click a trade in the table above to see a full breakdown of the value gained and lost for each user."
          )
        ),
        fluidRow(
          panel(
            width = 6,
            title = uiOutput("individual_trade_title", inline = TRUE),
            DTOutput("individual_trade")
          ),
          panel(
            width = 6,
            title = "Grade over Time",
            p(
              "Each team's value gained on each date since the trade: realized value from the trade
              through that date plus future value that date. The dashed line marks the trade; KeepTradeCut
              values were sparse in 2024, so an early trade's first point can come months later."
            ),
            plotlyOutput("trade_grade_time", height = "320px")
          )
        ),
        panel(
          title = "Trade Winners",
          p("The total value gained or lost from all trades."),
          DTOutput("trade_winners")
        ),
        panel(
          title = "Trade Winners over Time",
          p(
            "Each team's total value gained or lost from all its trades on each date, graded the same
            way as the table above: realized value through that date plus future value that date."
          ),
          selectizeInput(
            inputId = "trade_highlight",
            label = "Highlight a Team",
            choices = c("None" = "none", users$display_name),
            selected = "none"
          ),
          plotlyOutput("trade_winners_time", height = "400px")
        )
      ),

      tabItem(
        # Page 6 Tab
        tabName = "trade_machine",
        h2("Trade Machine"),
        panel(
          title = "Build a Trade",
          p(
            "This Trade Machine compares the projected future value of various assets in a potential trade.
        It outputs the net future value and net value for the rest of the current season."
          ),
          p(
            "Please note that
        fantasy trades are incredibly contextual. Consider your own team composition
        and championship window carefully before making a trade. Like many trade calculators,
        Trade Machine treats values as additive, but, obviously, this is an approximate way to compute
        value (for example, 1 first round pick is more valuable than 3 third round picks, even though the sum of the latter's
        KTC value is higher). The ",
            strong("value added"),
            " metric helps account for this, but nothing is perfect. Also, please note
          that the model has no direct injury input. A player's future value will dynamically respond to an injury,
          but the response is indirect and lagged."
          ),
          p(
            "Select two teams and the assets each would send (one side can be empty). If one team receives more players
            than it sends, it must drop players, so the trade is adjusted by the value of the average add or drop."
          ),
          fluidRow(
            column(
              6,
              selectizeInput(
                inputId = "trade_machine_team1",
                label = "Select Team 1",
                choices = users$display_name,
                selected = users$display_name[1],
                options = list(
                  placeholder = "Start typing...",
                  maxOptions = nrow(users) # Limit the number of suggestions shown
                )
              )
            ),
            column(
              6,
              selectizeInput(
                inputId = "trade_machine_team2",
                label = "Select Team 2",
                choices = users$display_name,
                selected = users$display_name[2],
                options = list(
                  placeholder = "Start typing...",
                  maxOptions = nrow(users) # Limit the number of suggestions shown
                )
              )
            )
          ),
          fluidRow(
            column(
              6,
              selectizeInput(
                inputId = "team1_assets",
                label = "Select Team 1 Assets",
                choices = NULL,
                multiple = TRUE, #enable multiple selections
                options = list(
                  placeholder = "Start typing...",
                  maxOptions = 100 # show every asset
                )
              )
            ),
            column(
              6,
              selectizeInput(
                inputId = "team2_assets",
                label = "Select Team 2 Assets",
                choices = NULL,
                multiple = TRUE, #enable multiple selections
                options = list(
                  placeholder = "Start typing...",
                  maxOptions = 100 # show every asset
                )
              )
            )
          )
        ),
        panel(
          title = "Verdict",
          uiOutput("trade_verdict")
        ),
        panel(
          title = "Value Exchanged",
          p(
            "The total value each team would receive, for the rest of the current season and in future value.
            Hover over a bar for the numbers."
          ),
          plotlyOutput("plot_trade_assets", height = "320px", width = "100%")
        ),
        fluidRow(
          panel(
            width = 6,
            title = uiOutput("team1_trade_outlook_title", inline = TRUE),
            DTOutput("team1_trade_outlook")
          ),
          panel(
            width = 6,
            title = uiOutput("team2_trade_outlook_title", inline = TRUE),
            DTOutput("team2_trade_outlook")
          )
        )
      ),

      tabItem(
        # Page 7 Tab
        tabName = "future_standings",
        h2("Future Standings"),
        p(
          "I simulate final standings over the next three years 50,000 times. In each simulation,
          I project the value added for each player and find the total value added for each fantasy team.
          Then, a team's weekly score is drawn around a replacement-level lineup plus its projected value added,
          and the season, playoffs and draft order are played out. This yields final standing,
          championship, and draft pick odds for each team."
        ),
        panel(
          title = uiOutput("odds_title", inline = TRUE),
          fluidRow(
            column(
              4,
              selectizeInput(
                inputId = "odds_type",
                label = "Select Odds",
                choices = odds_choices,
                selected = "champion"
              )
            ),
            column(
              4,
              selectizeInput(
                inputId = "odds_season",
                label = "Select a Season",
                choices = setdiff(names(champion_odds), "team")
              )
            ),
            column(
              4,
              selectizeInput(
                inputId = "odds_highlight",
                label = "Highlight a Team",
                choices = c("None" = "none", users$display_name),
                selected = "none"
              )
            )
          ),
          fluidRow(
            column(
              5,
              p(
                "Odds (%) for each of the next three seasons; the selected season is shaded."
              ),
              DTOutput("odds_table")
            ),
            column(
              7,
              uiOutput("odds_time_title"),
              p(
                "Each team's odds for the selected season on every date since it entered the
                three-season window. As the season is played, the lines settle at 0% or 100%.
                Hover over a line for the team."
              ),
              plotlyOutput("odds_time", height = "420px")
            )
          )
        ),
        panel(
          title = uiOutput("finish_odds_title", inline = TRUE),
          selectizeInput(
            inputId = "standings_season",
            label = "Select a Season",
            choices = unique(finish_odds$season),
            selected = min(finish_odds$season, Inf)
          ),
          p(
            "Each team's chance (%) of every final position, with teams in order of their average
            finish. 1st is the champion and 2nd the runner-up, then the semifinal losers and the
            first-round losers (each pair by regular-season record), then everyone else by record.
            This order, reversed, is the next draft's order. Darker cells are more likely."
          ),
          DTOutput("finish_odds")
        )
      ),

      tabItem(
        # Page 8 Tab
        tabName = "rankings",
        h2("Player Rankings"),
        panel(
          title = "Players Ranked by Future Value",
          p(
            "Players' future value, ranked and displayed over time.
          Select a position to see the top players of that position."
          ),
          selectizeInput(
            inputId = "enter_position",
            label = "Select Positions",
            choices = c("All", "QB", "RB", "WR", "TE"),
            multiple = TRUE, # enable multiple selections
            selected = "All",
            options = list(
              placeholder = "Start typing...",
              maxOptions = 5 # Limit the number of suggestions shown
            )
          ),
          DTOutput("players_top_future_value")
        ),
        fluidRow(
          panel(
            width = 6,
            title = "Future Value over Time",
            selectizeInput(
              inputId = "enter_players",
              label = "Select Players",
              choices = player_choices,
              selected = top_players, # the top three by future value
              multiple = TRUE, #enable multiple selections
              options = list(
                placeholder = "Start typing...",
                maxOptions = 5 # Limit the number of suggestions shown
              )
            ),
            p(
              "Demonstrates a player's future value at different points in the league history. Please note that
          these estimations were conducted at irregular intervals until June 2025. Note that a player's value will
          gradually decrease over the course of a season as the player ages and has fewer expected games remaining in his career.
          There are some notable exceptions, typically when a player dramatically exceeds expectations."
            ),
            plotlyOutput("future_value_over_time")
          ),
          panel(
            width = 6,
            title = "Compare Future Value with Similar Players",
            p(
              "Select a single player and see the trajectory of similar players of the same position."
            ),
            selectizeInput(
              inputId = "enter_player",
              label = "Select a Player",
              choices = player_choices,
              multiple = FALSE, #enable multiple selections
              options = list(
                placeholder = "Start typing...",
                maxOptions = 5 # Limit the number of suggestions shown
              )
            ),
            plotlyOutput("comparable_future_value")
          )
        )
      ),

      tabItem(
        tabName = "current_matchups",
        h2("Current Matchups"),
        if (nrow(current_matchups) == 0) {
          panel(
            title = "No Games This Week",
            p(
              "There are no games left this season. Future Standings has the
              championship odds, and the matchups return with Week 1."
            )
          )
        } else {
          tagList(
            panel(
              title = str_c(
                "Week ",
                current_matchups$week[1],
                if (matchups_playoffs) " Playoff Matchups" else " Matchups"
              ),
              p(
                if (matchups_playoffs) {
                  "This week's playoff games, in bracket order. Only the winners bracket changes the
                  final standings and the next draft order: the first-round losers pick 7th and 8th
                  and the semifinal losers 9th and 10th, each pair by regular-season record. The 3rd
                  and 5th place games and the toilet bowl change nothing, so their teams' odds don't
                  move. Win probabilities integrate the Future Standings and Elo models. The odds and
                  draft slots are derived from "
                } else {
                  "This week's games, ordered by league impact on championship odds (50%), playoff odds (30%), and the
                value of the draft position (20%). Win probabilities integrate the Future
                Standings and Elo models. The odds and draft slots are derived from "
                },
                format(
                  sum(matchup_scenarios$n) / nrow(users),
                  big.mark = ",",
                  scientific = FALSE
                ),
                " simulations. This does not update as games are played and players accrue points."
              ),
              div(
                class = "matchup-grid",
                map(unique(current_matchups$game), \(g) {
                  matchup_card(current_matchups[current_matchups$game == g, ])
                })
              )
            ),
            panel(
              title = "Playoff Machine",
              p(
                "Pick winners for this week's games to see how the season may finish.",
                if (matchups_playoffs) {
                  " The 3rd and 5th place games and the toilet bowl change no team's finish, so they
                  aren't here."
                }
              ),
              div(
                class = "whatif-grid",
                map(whatif_games, \(g) {
                  whatif_picker(current_matchups[current_matchups$game == g, ])
                })
              ),
              actionButton("whatif_clear", "Clear picks", class = "btn-sm"),
              uiOutput("whatif_note"),
              # keeps its height while it redraws (see the script in the page head)
              div(class = "keep-height", DTOutput("whatif_finish"))
            )
          )
        }
      ),

      tabItem(
        tabName = "activity",
        h2("Activity Rating"),
        panel(
          title = "Fantasy Team Activity Ranking",
          p(
            "Following the formula written by Noah Gernenz,
            each week a team scores points for an efficient lineup and making roster moves. It
            loses points for empty roster spots and questionable benchings."
          ),
          selectizeInput(
            inputId = "activity_season",
            label = "Select a Season",
            choices = sort(unique(activity_weekly$season), decreasing = TRUE)
          ),
          DTOutput("activity_standings")
        ),
        panel(
          title = "Rolling Score",
          p(
            "Each team's activity score over its last 14 regular-season weeks. Hover for the rolling score."
          ),
          selectizeInput(
            inputId = "activity_highlight",
            label = "Highlight a Team",
            choices = c("None" = "none", users$display_name),
            selected = "none"
          ),
          plotlyOutput("activity_rolling", height = "440px")
        ),
        panel(
          title = uiOutput("activity_grid_title", inline = TRUE),
          p("Each team's score every week of the season selected above."),
          DTOutput("activity_grid")
        ),
        panel(
          title = uiOutput("activity_penalties_title", inline = TRUE),
          p(
            "Empty roster spots and questionable benching logged."
          ),
          selectizeInput(
            inputId = "activity_team",
            label = "Select a Team",
            choices = c("All teams", sort(users$display_name))
          ),
          DTOutput("activity_penalties")
        )
      ),

      tabItem(
        tabName = "best_available",
        h2("Best Available"),
        panel(
          title = "Best Available Unrostered Players",
          radioButtons(
            inputId = "best_position",
            label = NULL,
            choices = c("All", "QB", "RB", "WR", "TE", "FLEX"),
            inline = TRUE
          ),
          DTOutput("best_available")
        ),
        panel(
          title = "Now or Later",
          p(
            "Best available players by projected value for the rest of the season (right) and by
            future value (up). Hover over a point for the player."
          ),
          plotlyOutput("best_available_plot", height = "460px")
        )
      ),

      tabItem(
        # Page 9 Tab
        tabName = "team_rankings",
        h2("Team Rankings"),
        p("Team rankings by Elo and total future value of assets."),
        panel(
          title = "Elo Rankings",
          p(
            "Elo is a simple rating system developed by physicist Dr. Arpad Elo. Each result is compared with what the ratings
            expected: beating a weaker team earns little, an upset earns a lot, and bigger margins of victory count more.
            The average Elo is 0 and ratings are discounted by 25% at the end of each season. Elo gives more weight to recent games,
            but all games have non-zero impact on the rating. Elo is simple to compute and interpret, but it is not a
            perfect fit for Fantasy sports. Teams have no direct impact on their opponent's score, but their 'Points Against' are factored
            into the score. For this reason, each week, I compute the adjustments as if each fantasy team had played
            all other teams in the league, and I average the adjustments together. This removes any scheduling
            bias from the rating. Elo is not a forward facing predictive metric, but it is useful to understand team strength over time."
          ),
          selectizeInput(
            inputId = "elo_highlight",
            label = "Highlight a Team",
            choices = c("None" = "none", users$display_name),
            selected = "none"
          ),
          plotlyOutput("elo_rankings", height = "400px", width = "100%")
        ),
        fluidRow(
          panel(
            width = 6,
            title = "Win Probability",
            p(
              "Elo also gives implied win probabilities. Select two teams to compare their win probability."
            ),
            fluidRow(
              column(
                6,
                selectizeInput(
                  inputId = "team1",
                  label = "Select Team 1",
                  choices = users$display_name,
                  selected = users$display_name[1],
                  options = list(
                    placeholder = "Start typing...",
                    maxOptions = nrow(users) # Limit the number of suggestions shown
                  )
                )
              ),
              column(
                6,
                selectizeInput(
                  inputId = "team2",
                  label = "Select Team 2",
                  choices = users$display_name,
                  selected = users$display_name[2],
                  options = list(
                    placeholder = "Start typing...",
                    maxOptions = nrow(users) # Limit the number of suggestions shown
                  )
                )
              )
            ),
            DTOutput("elo_win_prob")
          ),
          panel(
            width = 6,
            title = "Total Future Assets",
            p(
              "Each team's total future value today, by position and draft picks. Hover over a bar for more information."
            ),
            plotlyOutput("future_assets", height = "440px")
          )
        ),
        panel(
          title = "High and Low Elo Rating",
          DTOutput("total_success"),
          p(
            style = "margin-top: 1rem;",
            strong("Composite rating"),
            "is a team's average Elo rating, measured as points above or below the league average of 0,
            over every week since the league began. While the peak and low show a team's best
            and worst moments, the composite rating rewards a team with continued success."
          )
        )
      ),

      tabItem(
        # Page 10 Tab
        tabName = "matchups",
        h2("Matchup History"),
        panel(
          title = uiOutput("matchups_title", inline = TRUE),
          p("Select a team to see historical records against opponents."),
          fluidRow(
            column(
              4,
              selectizeInput(
                inputId = "matchups_team_name",
                label = "Select a Team",
                choices = users$display_name,
                selected = users$display_name[1],
                options = list(
                  placeholder = "Start typing...",
                  maxOptions = nrow(users) # Limit the number of suggestions shown
                )
              )
            ),
            column(
              4,
              selectizeInput(
                inputId = "team_seasons",
                label = "Select Seasons",
                choices = unique(team_records_df$season),
                multiple = TRUE, #enable multiple selections
                selected = max(team_records_df$season),
                options = list(
                  placeholder = "Start typing...",
                  maxOptions = length(unique(team_records_df$season)) # Limit the number of suggestions shown
                )
              )
            ),
            column(
              4,
              selectizeInput(
                inputId = "enter_round",
                label = "Select Rounds",
                choices = c("All", unique(team_records_df$round)),
                multiple = TRUE, #enable multiple selections
                selected = "All",
                options = list(
                  placeholder = "Start typing...",
                  maxOptions = length(c("All", unique(team_records_df$round))) # Limit the number of suggestions shown
                )
              )
            )
          ),
          DTOutput("matchup_history")
        )
      ),

      tabItem(
        # Page 11 Tab
        tabName = "history",
        h2("League History"),
        p(
          "This page lists the league champions and notable records set in the league."
        ),
        fluidRow(
          panel(width = 4, title = "Championships", DTOutput("championship")),
          panel(width = 4, title = "Finals", DTOutput("finalists")),
          panel(width = 4, title = "Playoff Appearances", DTOutput("playoffs"))
        ),
        panel(
          title = "Records",
          fluidRow(
            column(
              6,
              selectizeInput(
                inputId = "enter_season_history",
                label = "Select Seasons",
                choices = unique(wins_df$season),
                multiple = TRUE, #enable multiple selections
                selected = max(wins_df$season),
                options = list(
                  placeholder = "Start typing...",
                  maxOptions = length(unique(wins_df$season)) # Limit the number of suggestions shown
                )
              )
            ),
            column(
              6,
              selectizeInput(
                inputId = "enter_round_history",
                label = "Select Game Types",
                choices = c("All", unique(wins_df$type)),
                multiple = TRUE, #enable multiple selections
                selected = "All",
                options = list(
                  placeholder = "Start typing...",
                  maxOptions = (length(unique(wins_df$type)) + 1) # Limit the number of suggestions shown
                )
              )
            )
          )
        ),
        fluidRow(
          panel(width = 6, title = "Most Wins", DTOutput("most_wins")),
          panel(
            width = 6,
            title = "Most Fantasy Points",
            DTOutput("most_points")
          )
        ),
        panel(
          title = "Most Fantasy Points in a Game",
          p(
            "Note: reverse the sort on this column to see the lowest team total in league history."
          ),
          DTOutput("highest_team_game")
        ),
        panel(
          title = "Player Records",
          selectizeInput(
            inputId = "enter_position_history",
            label = "Select Positions",
            choices = c("All", unique(value_added$position)),
            multiple = TRUE, #enable multiple selections
            selected = "All",
            options = list(
              placeholder = "Start typing...",
              maxOptions = length(unique(value_added$position)) + 1 # Limit the number of suggestions shown
            )
          )
        ),
        fluidRow(
          panel(
            width = 6,
            title = "Player's Total Fantasy Points (as a starter)",
            DTOutput("player_highest_season")
          ),
          panel(
            width = 6,
            title = "Player's Total Realized Value",
            DTOutput("player_highest_va_season")
          )
        ),
        panel(
          title = "Player's Most Fantasy Points in a Game (as a starter)",
          DTOutput("player_best_game")
        )
      ),

      tabItem(
        # Page 12 Tab
        tabName = "modeling",
        h2("Model Explanations and Fit"),
        withMathJax(),
        p(
          "This site makes dozens of projections and draws substantial conclusions. Why should you trust them? Let me try to convince you."
        ),
        h4("Value Added"), # mathematically show
        p(
          "Debates are waged and numbers are crunched to project the future of fantasy players, but far less attention is devoted
        to understanding their realized value. As the saying goes, 'the best way to predict the future is to study the past.'
        To address this, I propose the ",
          strong("value added"),
          "
        metric, which summarizes the contribution a player has made to a fantasy team relative
        to his position-specific replacement level."
        ),
        p(
          "Let \\(x_{j w}\\) denote the fantasy points scored by player \\(j\\) in week \\(w = 1, \\ldots, 17\\)
        of a season. Players earn points only when started, so let
        \\(S_w\\) denote the set of starters in week \\(w\\). A player’s position
        determines their potential replacement. There are eight lineup types:",
          "\\[P = \\{\\text{QB, RB, WR, TE, SUPERFLEX, FLEX, K, DST} \\}.\\]"
        ),
        p(
          "Replacement players are determined using pre-game projections \\(\\hat{x}_{j w}\\).
        The replacement-level player for position \\(p\\), team \\(T\\), and week \\(w\\) is defined as",
          "\\[j^{*}_{p T w} = \\arg\\max_{j \\in p \\cap S_w^c \\cap T} \\hat{x}_{j w},\\]"
        ),
        p(
          "If the team's best bench option \\(j^{*}\\) is projected below the best free agent, the replacement output is
        instead the mean actual points of the three highest-projected free agents."
        ),
        p(
          "The realized replacement output is",
          "\\[r_{p T w} = x_{j^{*}_{p T w} w}.\\]"
        ),
        p(
          "The realized replacement output is very volatile across each week and team. A more stable estimate of the replacement value
        is obtained by averaging across teams:",
          "\\[\\bar{r}_{p w} = \\frac{1}{12}\\sum_{T} r_{p T w}.\\]"
        ),
        p(
          "Even this estimate can fluctuate some week to week, so I smooth the weekly replacement estimate \\(\\bar{r}_{p w}\\) toward
        the season-long average at each position, yielding the weighted-weekly replacement:",
          "\\[wr_{p w} = (1- \\alpha) \\bar{r}_{p w} + \\alpha \\frac{1}{W} \\sum_{u = 1}^{W} \\bar{r}_{p u},\\]",
          "where \\(W\\) is the number of weeks played so far and \\(\\alpha \\in (0, 1)\\) is a mixing parameter.
          I set \\(\\alpha = 0.3\\)."
        ),
        p(
          "Finally, value added for player \\(j\\) in week \\(w\\) is defined",
          "\\[
          v_{j w} =
            \\begin{cases}
            x_{j w} - wr_{p w}, & \\text{if } j \\in S_w \\\\
            0, &\\text{otherwise,} \\end{cases}
            \\]"
        ),
        p(
          "and the value added over the course of an entire season is",
          "\\[
          sv_j = \\sum_{w = 1}^{17} v_{j w}.
          \\]"
        ),

        h4("Future Value"), # math, model
        p(
          "Now that we have measurements of each player's worth over the course of an entire season,
        it is useful to model this quantity in order to predict a player's future success prior to a season.
        At the beginning of a season \\(t\\), I observe each player's age \\(a_{j t}\\), KeepTradeCut value \\(k_{j t}\\),
        position \\(p_{j t}\\). I model the player's value added over the course of the subsequent season as",
          "\\[sv_{j, t + 1} = f_{\\text{BART}}(a_{j t}, k_{j t}, p_{j t}) + \\epsilon_{j, t + 1}, \\\\
          \\epsilon_{j, t + 1} = \\sigma_{j, t + 1} z_{j, t + 1}\\]",
          "where \\(z_{j, t + 1}\\) is drawn from the empirical distribution of standardized out-of-fold residuals.",
          "The residual scale is modeled as",
          "\\[\\mathbb{E}|\\epsilon_{j, t + 1}| = g_{\\text{GAM}}(a_{j t}, k_{j t}, p_{j t}) \\]",
          "The mean structure is modeled using Bayesian Additive Regression Trees (BART),
        while heteroskedasticity in the residuals is accommodated by modeling the expected absolute residual
        (\\(\\sigma = \\mathbb{E}|\\epsilon|\\sqrt{\\pi/2}\\)) as a smooth
        function of the same covariates using a generalized additive model (GAM)."
        ),
        p(
          "It is clear that seasonal value added is not linear in age or KeepTradeCut value. Players tend to peak at a certain age,
        and value added accelerates nonlinearly as KeepTradeCut value increases. While many modeling techniques would struggle to identify
        these patterns, BART is well suited to learning complex, nonlinear relationships. Moreover, younger players tend to exhibit
        greater volatility than older players, and the player's KeepTradeCut and position are informative about their uncertainty.
        Modeling the residual scale using these allows uncertainty quantification to adapt to player-specific conditions."
        ),
        p(
          "Below, I display the projected seasonal value added across a range of predictor values. The shaded portion
        denotes the 80% credible region. Each panel corresponds to a fixed player age, the x-axis
        represents the player's pre-season KeepTradeCut value, and the color indicates the player's position. The stepwise behavior
        observed along the x-axis is characteristic of the BART framework. Notably, uncertainty is substantially larger for younger players."
        ),
        p("Hover over a line for the age, position, and values."),
        plotlyOutput("sva_fit", height = "560px", width = "100%"),
        p(
          "To model a player's entire career, seasonal value added is predicted iteratively over multiple years.
        Age and position naturally carry forward from one season to the next, but the KeepTradeCut value requires additional modeling.
        I therefore model a player's KeepTradeCut at the beginning of the next season using an additional BART model:",
          "\\[k_{j t + 1} = f_{\\text{BART}}(a_{j t}, sv_{j t + 1}, p_{j t}, k_{j t}) + \\delta_{j t + 1}, \\\\
        \\delta_{j t + 1} = \\tau_{j t + 1} z_{j t + 1},\\]",
          "where \\(z_{j, t+1}\\) is drawn from the empirical distribution of standardized out-of-fold residuals.
        The residual scale is modeled as",
          "\\[\\log \\tau_{j t + 1} = g_{\\text{GAM}}(a_{j t}, sv_{j t + 1}, p_{j t}, k_{j t}). \\]"
        ),
        p(
          "Here, I plot the projected KeepTradeCut value for a player with a preseason KeepTradeCut value of 5,000.
        As before, the shaded areas represent 80% credible intervals, color denotes player position, and the x-axis
        is the total seasonal value added. Interestingly, the greatest uncertainty is observed among
        underperforming players, particularly at older ages."
        ),
        p("Hover over a line for the age, position, and values."),
        plotlyOutput("ktc_fit", height = "560px", width = "100%"),
        p(
          "By iterating these two models, a player's entire career trajectory can be simulated year by year. Posterior samples are generated
        at each season and propagated forward through subsequent models, with downsampling used to mitigate computational cost.
        Additional constraints are imposed to prevent unrealistic extrapolation (for example, predicting performance for 50-year-old players)."
        ),
        p(
          "Finally, a player's future value is a discounted sum of his expected seasonal value added
          over the next eight seasons, where each season's expectation counts below-replacement outcomes as zero.
          During the season, the current season is weighted by the share remaining and is not discounted:",
          "\\[f_j = \\sum_{t=0}^7 (1-\\gamma)^t \\, \\mathbb{E}\\left[\\max(sv_{j t}, 0)\\right],\\]",
          "where \\(\\gamma = 0.05 \\) is the temporal discount factor."
        ),

        h4("Draft Picks"), # math, model
        p(
          "One of the most challenging assets to value in a dynasty Fantasy Football league is a rookie draft pick.
        Under this framework, however, draft pick valuation becomes a straightforward modeling task.
        The player's total value is defined as the sum of his realized value and discounted future value:",
          "\\[t_j = \\sum_{t = 1}^{\\tau} sv_{j t} + f_j,\\]",
          "where \\(\\tau\\) denotes the number of seasons the player has already completed."
        ),
        p(
          "To isolate the value of a draft pick, I model a player's total value added as a function of their
        draft position \\(d_j\\):",
          "\\[t_j =  \\beta_0 + \\beta_1 d_j + \\beta_2 \\sqrt{d_j} + \\epsilon_j, \\\\
        \\epsilon_j = \\sigma_j z_j, \\\\
        z_j \\sim N(0, 1).\\]",
          "Here, \\(\\sigma_j^2\\) represents player-specific variance,
        allowing for heteroskedasticity across draft positions."
        ),
        p(
          "I assign the regression coefficients \\(\\beta\\) a standard g-prior and model the log variance as a linear function of
          the same pick terms, \\(\\log \\sigma_j^2 = \\gamma_0 + \\gamma_1 d_j + \\gamma_2 \\sqrt{d_j}\\),
          sampled with a Metropolis-Hastings step inside the Gibbs sampler. The full MCMC implementation is available at ",
          a(
            "GitHub",
            href = "https://github.com/CalebSkinner1/FantasyDynasty/blob/main-branch/Modeling/MCMC%20Samplers.R",
            target = "_blank"
          ),
          "."
        ),
        p(
          "I plot drafted players' Total Value Added across their rookie draft position. The blue line is the median projected
        value, while the shaded region corresponds to 95% credible intervals. Pick values used elsewhere on the site are the posterior mean,
        which sits above the median because a few picks become stars. Hover on the point to see the player's name."
        ),
        plotlyOutput("draft_fit", height = "400px", width = "100%"),

        h4("Future Standings"), # math, model
        p(
          "Finally, I leverage the simulated player career trajectories to predict the outcomes of future
        fantasy matchups. I approximate the strength \\(s_T\\) of a fantasy team \\(T\\) by summing the projected
        season value added of the top twelve players on the roster:
          \\[\\tilde{s}_{T} = \\sum_{j \\in T_{12}} \\tilde{sv}_{j}. \\]"
        ),
        p(
          "I model the team's weekly score as normally distributed around the league's replacement-level lineup
          plus the team's projected value added spread across the season's 17 weeks:",
          "\\[o_{T w} \\sim N\\left(R + \\tilde{s}_T / 17, \\sigma^2\\right),\\]",
          "where \\(R\\) is the summed replacement level of a starting lineup and \\(\\sigma \\approx 22\\) is the
          typical week-to-week standard deviation of a team's score around its own season average. I estimate
          it as the pooled within-team-season standard deviation of regular season scores,",
          "\\[\\hat{\\sigma}^2 = \\frac{1}{N - G}\\sum_{T,t}\\sum_{w}\\left(o_{T t w} - \\bar{o}_{T t}\\right)^2,\\]",
          "where \\(N\\) is the number of team-weeks and \\(G\\) the number of team-seasons.
          Currently \\(\\hat{\\sigma} \\approx 22\\) points."
        ),
        p(
          "To simulate each fantasy matchup within a given season, I draw new noise terms
        \\(\\tilde{\\epsilon}_{T w} \\sim N(0, \\hat{\\sigma}^2)\\) and generate weekly outcomes:",
          "\\[\\tilde{o}_{T w} = R + \\tilde{s}_T / 17 + \\tilde{\\epsilon}_{T w}\\]"
        ),
        p(
          "Because the weekly schedule is known, simulated weekly outputs for each team are sufficient to generate
        complete season outcomes. To associate probabilities with each possible finishing position, we generate 50,000 independent
        simulations, with each drawing a fresh projection for every player and draft pick each season. After simulating both the regular season and playoffs,
        draft positions are determined and incorporated into each team's asset portfolio. By iterating this process,
        I generate projected league standings for the next three seasons."
        ),
      )
    )
  )
)

# Define Server
server <- function(input, output, session) {
  # Every chart is cached with bindCache(): it is drawn once for each set of the inputs
  # it is keyed on and then reused for every visitor until the app restarts. The data
  # changes only when the app is redeployed, so each chart is drawn about once per deploy.
  # Links between pages --------------------------------------------------------
  # a player or team name clicked in any table opens its page (see the script in the
  # page head)
  observeEvent(input$goto_player, {
    updateSelectizeInput(session, "player_name", selected = input$goto_player)
    updateTabItems(session, "sidebar", selected = "players")
  })

  observeEvent(input$goto_team, {
    updateSelectizeInput(session, "team_name", selected = input$goto_team)
    updateTabItems(session, "sidebar", selected = "teams")
  })

  # a home page tile or card opens its tab
  observeEvent(input$goto_tab, {
    updateTabItems(session, "sidebar", selected = input$goto_tab)
  })

  # the trade and transaction shown in the Trade Grades and Transaction Grades breakdowns:
  # set by clicking a row in their tables or a team-change marker on a player's chart
  selected_trade <- reactiveVal(as.character(lopsided_trades$trade_id[1]))
  selected_transaction <- reactiveVal(as.character(top_transactions$transaction_id[
    1
  ]))

  # Reactivity for Page 1
  # input$player_name is the player's player_id; player_label() is his name

  player_label <- reactive({
    req(input$player_name)
    names(player_choices)[match(input$player_name, player_choices)]
  })

  output$player_image <- renderUI({
    # user image
    req(input$player_name)
    image_url <- player_headshot |>
      filter(player_id == input$player_name) |>
      slice(1) |>
      pull(headshot_url)

    # Sleeper's default player avatar when there is no headshot or it fails to load (and
    # a plain silhouette if that fails too)
    player_default <- "https://sleepercdn.com/images/v2/icons/player_default.webp"
    silhouette <- str_c(
      "data:image/svg+xml;utf8,<svg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 100 100'>",
      "<circle cx='50' cy='36' r='20' fill='%23c3c2b7'/>",
      "<path d='M14 96c4-22 20-32 36-32s32 10 36 32z' fill='%23c3c2b7'/></svg>"
    )
    if (length(image_url) != 1 || is.na(image_url)) {
      image_url <- player_default
    }

    tags$img(
      src = image_url,
      height = "150px",
      alt = player_label(),
      onerror = str_c(
        "this.onerror = function() { this.onerror = null; this.src = \"",
        silhouette,
        "\"; };",
        "this.src = \"",
        player_default,
        "\";"
      )
    )
  })

  output$player_bio <- renderUI({
    req(input$player_name)
    bio <- player_bio(input$player_name)
    div(
      class = "stat-grid four", # two rows of four (player_bio)
      # a tile with a link opens what is behind it (tile_links); the others are plain
      pmap(bio, \(label, value, detail, link) {
        contents <- list(
          div(class = "stat-label", label),
          div(class = "stat-value", value),
          div(class = "stat-detail", detail)
        )
        if (is.na(link)) {
          div(class = "stat-tile", contents)
        } else {
          a(
            class = "stat-tile tile-link",
            href = "#",
            `data-id` = link,
            contents
          )
        }
      })
    )
  })

  output$plot_future_value <- renderPlotly({
    req(input$player_name)
    plot_future_value(input$player_name)
  }) |>
    bindCache(input$player_name)

  output$player_value_over_time <- renderPlotly({
    req(input$player_name)
    plot_over_time(
      future_value_time,
      input$player_name,
      moves = player_moves,
      source = "player_moves"
    ) |>
      event_register("plotly_click")
  }) |>
    bindCache(input$player_name)

  # a click on a team-change marker opens that trade or transaction (priority "event" so
  # clicking the same marker again still opens it; event_data warns until the chart has
  # been drawn once)
  # show a trade's breakdown on Trade Grades, selecting its row in Lopsided Trades
  open_trade <- function(id) {
    selected_trade(id)
    row <- match(id, as.character(lopsided_trades$trade_id))
    if (length(input$trade_teams) > 0) {
      # all trades again: the table redraws with this trade selected
      updateSelectizeInput(session, "trade_teams", selected = character(0))
    } else if (!is.na(row)) {
      dataTableProxy("trade_lopsided") |>
        selectRows(row) |>
        selectPage((row - 1) %/% 5 + 1)
    }
    updateTabItems(session, "sidebar", selected = "trade")
  }

  # the home page's latest trade tile
  observeEvent(input$goto_trade, open_trade(input$goto_trade))

  move_click <- reactive(suppressWarnings(
    event_data("plotly_click", source = "player_moves", priority = "event")
  ))
  # an error in an observer ends the session (the page then offers to reload), so a click
  # that can't be read is logged and ignored instead. The key can arrive as a list.
  observeEvent(move_click(), {
    tryCatch(
      {
        key <- as.character(unlist(move_click()$key))
        if (length(key) != 1 || !grepl("|", key, fixed = TRUE)) {
          return()
        }
        target <- strsplit(key, "|", fixed = TRUE)[[1]]
        if (target[1] == "trade") {
          open_trade(target[2])
        } else {
          selected_transaction(target[2])
          row <- match(target[2], as.character(top_transactions$transaction_id))
          if (!identical(input$transaction_team, "All teams")) {
            # all transactions again: the table redraws with this one selected
            updateSelectizeInput(
              session,
              "transaction_team",
              selected = "All teams"
            )
          } else if (!is.na(row)) {
            dataTableProxy("top_transaction") |>
              selectRows(row) |>
              selectPage((row - 1) %/% 5 + 1)
          }
          updateTabItems(session, "sidebar", selected = "transaction")
        }
      },
      error = function(e) {
        message("team-change click failed: ", conditionMessage(e))
      }
    )
  })

  output$tabulate_realized_value_title <- renderUI({
    #title
    req(input$player_name, input$player_season) #require input
    h3(str_c(player_label(), " Seasons"))
  })

  output$tabulate_realized_value <- renderDT({
    #table 2
    req(input$player_name, input$player_season)
    tabulate_realized_value(
      value_added,
      input$player_name,
      input$player_season,
      shiny = TRUE
    ) |>
      dt(page = 5)
  })

  output$weekly_results <- renderPlotly({
    #second plot
    req(input$player_name, input$player_season) #require input
    weekly_results(value_added, input$player_name, input$player_season)
  }) |>
    bindCache(input$player_name, input$player_season)

  # Reactivity for Page 2

  observeEvent(input$team_season, {
    weeks <- value_added |>
      filter(season == max(as.numeric(input$team_season))) |>
      distinct(week) |>
      arrange(week) |>
      pull(week)

    updateSelectizeInput(
      session,
      "team_week",
      choices = weeks,
      selected = max(weeks)
    )
  })

  output$image_ui <- renderUI({
    # user image
    req(input$team_name)
    image_url <- avatar |>
      filter(display_name == input$team_name) |>
      pull(avatar_url)

    tags$img(src = image_url, height = "150px")
  })

  output$team_bio <- renderUI({
    req(input$team_name)
    bio <- team_bio(input$team_name)
    div(
      class = "stat-grid four", # two rows: this season, then all time
      # each tile opens the page behind it (tile_links)
      pmap(bio, \(label, value, detail, link) {
        a(
          class = "stat-tile tile-link",
          href = "#",
          `data-id` = link,
          div(class = "stat-label", label),
          div(class = "stat-value", value),
          div(class = "stat-detail", detail)
        )
      })
    )
  })

  # where each Fantasy Teams tile goes: the tab, the section to scroll to (by an output or
  # input in it), and the inputs to set there first (the History records start at this season or all seasons, both
  # regular season only)
  tile_links <- list(
    records_season = list(
      tab = "history",
      scroll = "enter_season_history",
      inputs = list(
        enter_season_history = max(wins_df$season),
        enter_round_history = "regular season"
      )
    ),
    future_assets = list(tab = "team_rankings", scroll = "future_assets"),
    playoff_odds = list(tab = "future_standings", scroll = "odds_table"),
    elo = list(tab = "team_rankings", scroll = "elo_rankings"),
    records_all = list(
      tab = "history",
      scroll = "enter_season_history",
      inputs = list(
        enter_season_history = unique(wins_df$season),
        enter_round_history = "regular season"
      )
    ),
    championships = list(tab = "history", scroll = "championship"),
    playoff_berths = list(tab = "history", scroll = "playoffs"),
    composite = list(tab = "team_rankings", scroll = "total_success"),

    # Individual Players tiles, for the player shown: his fantasy team's page (or Best
    # Available at his position when he is on no roster), Player Rankings at his position
    # with him added to the comparison, and the sections lower on his own page
    player_team = function() {
      team <- first(
        assets_df$display_name[assets_df$player_id == input$player_name],
        default = NA
      )
      if (is.na(team)) {
        position <- first(basic_info_df$position[
          basic_info_df$player_id == input$player_name
        ])
        list(
          tab = "best_available",
          scroll = "best_available",
          radios = list(best_position = position)
        )
      } else {
        list(
          tab = "teams",
          scroll = "team_name",
          inputs = list(team_name = team)
        )
      }
    },
    player_rankings = function() {
      position <- first(basic_info_df$position[
        basic_info_df$player_id == input$player_name
      ])
      list(
        tab = "rankings",
        scroll = "players_top_future_value",
        inputs = list(
          enter_position = position,
          enter_players = union(input$enter_players, input$player_name)
        )
      )
    },
    player_weekly = list(tab = "players", scroll = "weekly_results"),
    player_realized = list(
      tab = "players",
      scroll = "tabulate_realized_value",
      inputs = list(player_season = unique(season_value_added$season))
    )
  )

  observeEvent(input$goto_tile, {
    link <- tile_links[[input$goto_tile]]
    req(link)
    if (is.function(link)) {
      link <- link()
    }
    iwalk(link$inputs, \(value, id) {
      updateSelectizeInput(session, id, selected = value)
    })
    iwalk(link$radios, \(value, id) {
      updateRadioButtons(session, id, selected = value)
    })
    updateTabItems(session, "sidebar", selected = link$tab)
    session$sendCustomMessage("scroll_to", link$scroll)
  })

  output$team_assets_title <- renderUI({
    #title
    req(input$team_name) #require input
    h3(str_c(input$team_name, " Top Assets"))
  })

  output$team_assets <- renderDT({
    #table 1
    req(input$team_name) # require input
    users |>
      filter(display_name == input$team_name) |>
      select(roster_id) |>
      pull() |>
      grab_team_assets(shiny = TRUE) |>
      dt(page = 5)
  })

  output$position_outlook_title <- renderUI({
    #title
    req(input$team_name) #require input
    h3(str_c(input$team_name, " Position Outlook"))
  })

  output$position_outlook <- renderDT({
    #table 2
    req(input$team_name) # require input
    users |>
      filter(display_name == input$team_name) |>
      select(roster_id) |>
      pull() |>
      position_outlook(shiny = TRUE) |>
      dt(paging = FALSE) # all six positions
  })

  output$team_value_time_title <- renderUI({
    req(input$team_name)
    h3(str_c(input$team_name, " Asset Value over Time"))
  })

  output$team_value_time <- renderPlotly({
    req(input$team_name)
    plot_team_value_time(team_value_time, input$team_name)
  }) |>
    bindCache(input$team_name)

  output$team_contributors_title <- renderUI({
    #title
    req(input$team_name, input$team_season) #require input
    h3(str_c(
      input$team_name,
      ": ",
      str_flatten(input$team_season, ", "),
      " Season"
    ))
  })

  output$team_contributors <- renderDT({
    #table 3
    req(input$team_name, input$team_season) # require input
    users |>
      filter(display_name == input$team_name) |>
      pull(roster_id) |>
      grab_team_contributors(input$team_season, shiny = TRUE) |>
      dt(page = 5)
  })

  output$team_realized_time_title <- renderUI({
    req(input$team_name, input$team_season)
    h3(str_c(input$team_name, ": Realized Value over Time"))
  })

  output$team_realized_time <- renderPlotly({
    req(input$team_name, input$team_season)
    users |>
      filter(display_name == input$team_name) |>
      pull(roster_id) |>
      plot_realized_value_time(input$team_season)
  }) |>
    bindCache(input$team_name, input$team_season)

  output$team_contributors_weekly_title <- renderUI({
    #title
    req(input$team_name, input$team_season) #require input
    h3(str_c(
      input$team_name,
      ": ",
      max(input$team_season),
      " Season Week ",
      input$team_week
    ))
  })

  output$team_contributors_weekly <- renderDT({
    #table 4
    req(input$team_name, input$team_season, input$team_week) # require input
    users |>
      filter(display_name == input$team_name) |>
      select(roster_id) |>
      pull() |>
      grab_team_contributors_weekly(
        input$team_season,
        input$team_week,
        shiny = TRUE
      ) |>
      dt(page = 12) # a full lineup and its total on one page
  })

  output$avenue_grades_title <- renderUI({
    #title
    req(input$team_name) #require input
    h3(str_c(input$team_name, " Avenue Grades"))
  })

  rid <- reactive({
    req(input$team_name)
    users |>
      filter(display_name == input$team_name) |>
      pull(roster_id)
  })

  output$avenue_grades <- renderDT({
    #table 5
    req(input$team_name) # require input
    overall_grades(value_avenues, rid(), shiny = TRUE) |> dt(paging = FALSE)
  })

  output$top_acquisitions_title <- renderUI({
    #title
    req(input$team_name, input$team_avenue) #require input
    h3(str_c(input$team_name, " Top Acquisitions"))
  })

  output$top_acquisitions <- renderDT({
    #table 6
    req(input$team_name, input$team_avenue) # require input
    top_acquisitions(
      acquisitions,
      rid(),
      enter_avenue = input$team_avenue,
      shiny = TRUE
    ) |>
      dt(page = 5)
  })

  output$worst_acquisitions_title <- renderUI({
    #title
    req(input$team_name, input$team_avenue) #require input
    h3(str_c(input$team_name, " Worst Acquisitions"))
  })

  output$worst_acquisitions <- renderDT({
    #table 7
    req(input$team_name, input$team_avenue) # require input
    worst_acquisitions(
      acquisitions,
      rid(),
      enter_avenue = input$team_avenue,
      shiny = TRUE
    ) |>
      dt(page = 5)
  })

  output$team_composition_title <- renderUI({
    #title
    req(input$team_name) #require input
    h3(str_c(input$team_name, " Team Composition"))
  })

  output$team_composition <- renderDT({
    #table 8
    req(input$team_name) # require input
    team_composition(player_avenues, rid(), shiny = TRUE) |>
      dt(paging = FALSE, percent = "Proportion")
  })

  # Reactivity for Page 3

  # "Initial Draft", "2025 Rookie Draft", or "All Draft" for titles
  draft_label <- function(draft) {
    if (draft == "All") "All Draft" else str_to_title(draft)
  }

  output$draft_ranking_title <- renderUI({
    #title
    req(input$draft_selection) #require input
    h3(str_c(draft_label(input$draft_selection), " Grades"))
  })

  output$draft_ranking <- renderDT({
    #table 1
    req(input$draft_selection) # require input
    draft_rankings(input$draft_selection, shiny = TRUE) |>
      dt(page = 12)
  })

  output$draft_grades_time_title <- renderUI({
    req(input$draft_selection)
    h3(str_c(draft_label(input$draft_selection), " Grades over Time"))
  })

  output$draft_grades_time <- renderPlotly({
    req(input$draft_selection)
    plot_draft_grades_time(
      draft_grades_time,
      input$draft_selection,
      input$draft_highlight
    )
  }) |>
    bindCache(input$draft_selection, input$draft_highlight)

  output$best_picks_title <- renderUI({
    #title
    req(input$draft_selection) #require input
    h3(str_c(
      str_to_title(input$draft_selection),
      " Best Picks",
      if (!input$draft_team %in% c("", "All teams")) {
        str_c(": ", input$draft_team)
      }
    ))
  })

  output$best_picks <- renderDT({
    #table 2
    req(input$draft_selection, input$draft_team) # require input
    best_picks(
      input$draft_selection,
      shiny = TRUE,
      enter_team = input$draft_team
    ) |>
      dt(page = 5)
  })

  output$worst_picks_title <- renderUI({
    #title
    req(input$draft_selection) #require input
    h3(str_c(
      str_to_title(input$draft_selection),
      " Worst Picks",
      if (!input$draft_team %in% c("", "All teams")) {
        str_c(": ", input$draft_team)
      }
    ))
  })

  output$worst_picks <- renderDT({
    #table 3
    req(input$draft_selection, input$draft_team) # require input
    worst_picks(
      input$draft_selection,
      shiny = TRUE,
      enter_team = input$draft_team
    ) |>
      dt(page = 5)
  })

  # Reactivity for Page 4

  output$transaction_winners <- renderDT({
    #table 1
    overall_transaction_winners |>
      shiny_edit_tables() |>
      dt(page = 12)
  })

  output$transaction_winners_time <- renderPlotly({
    plot_winners_time(transaction_winners_time, input$transaction_highlight)
  }) |>
    bindCache(input$transaction_highlight)

  # the transactions in the table: all, or one team's (Select a Team)
  transactions_shown <- reactive({
    transactions_of(input$transaction_team %||% "All teams")
  })

  output$top_transaction <- renderDT({
    #table 2: click a row to see its breakdown below (the first row to start)
    shown <- transactions_shown()
    shown |>
      select(-transaction_id) |>
      shiny_edit_tables() |>
      dt(
        page = 5,
        dom = "ftip",
        selection = list(
          mode = "single",
          selected = row_of(
            isolate(selected_transaction()),
            shown$transaction_id
          )
        ),
        options = list(
          displayStart = page_start(
            isolate(selected_transaction()),
            shown$transaction_id
          )
        )
      )
  })

  # transaction_id of the clicked row
  observeEvent(input$top_transaction_rows_selected, {
    selected_transaction(as.character(transactions_shown()$transaction_id[
      input$top_transaction_rows_selected
    ]))
  })

  output$individual_transaction_title <- renderUI({
    txn <- total_transaction_value[[selected_transaction()]]
    h3(str_c(
      txn$team_name[1],
      "'s ",
      txn$season[1],
      " W",
      txn$week[1],
      " Transaction"
    ))
  })

  output$individual_transaction <- renderDT({
    #table 3
    inspect_individual_transaction(selected_transaction(), shiny = TRUE) |>
      dt(page = 12)
  })

  output$transaction_grade_time <- renderPlotly({
    team <- total_transaction_value[[selected_transaction()]]$team_name[1]
    plot_transaction_grade_time(
      transaction_grades_time,
      selected_transaction(),
      team
    )
  }) |>
    bindCache(selected_transaction())

  # Reactivity for Page 5

  output$trade_winners <- renderDT({
    #table 1
    overall_trade_winners |>
      shiny_edit_tables() |>
      dt(page = 12)
  })

  output$trade_winners_time <- renderPlotly({
    plot_winners_time(trade_winners_time, input$trade_highlight)
  }) |>
    bindCache(input$trade_highlight)

  # the trades in the table: all, one team's, or those between two teams
  trades_shown <- reactive({
    trades_with(input$trade_teams)
  })

  # whose side the table shows (nothing with no team selected)
  output$trade_lopsided_title <- renderUI({
    teams <- input$trade_teams
    req(teams)
    h3(str_c(teams[1], "'s Trades", if (length(teams) == 2) str_c(" with ", teams[2])))
  })

  output$trade_lopsided <- renderDT({
    #table 2: click a row to see its breakdown below (the first row to start)
    shown <- trades_shown()
    shown |>
      select(-trade_id) |>
      shiny_edit_tables() |>
      dt(
        page = 5,
        dom = "ftip",
        selection = list(
          mode = "single",
          selected = row_of(isolate(selected_trade()), shown$trade_id)
        ),
        options = list(
          displayStart = page_start(isolate(selected_trade()), shown$trade_id)
        )
      )
  })

  # trade_id of the clicked row
  observeEvent(input$trade_lopsided_rows_selected, {
    selected_trade(as.character(trades_shown()$trade_id[
      input$trade_lopsided_rows_selected
    ]))
  })

  output$individual_trade_title <- renderUI({
    trade <- total_trade_value[[selected_trade()]]
    teams <- trade |>
      select(team_name) |>
      distinct() |>
      map_chr(~ str_c(.x, collapse = ", "))
    h3(str_c(trade$season[1], " W", trade$week[1], " Trade between ", teams))
  })

  output$individual_trade <- renderDT({
    #table 3
    inspect_individual_trade(selected_trade(), shiny = TRUE) |>
      dt(page = 12)
  })

  output$trade_grade_time <- renderPlotly({
    plot_trade_grade_time(trade_grades_time, selected_trade())
  }) |>
    bindCache(selected_trade())

  # Reactivity for Page 6

  observeEvent(input$trade_machine_team1, {
    # Get the choices based on selected category
    selected_choices <- filter(
      assets_df,
      display_name == input$trade_machine_team1
    ) |>
      pull(name_code)

    # Update the second selectizeInput with new choices
    updateSelectizeInput(
      session,
      "team1_assets",
      choices = selected_choices,
      selected = NULL
    )
  })

  observeEvent(input$trade_machine_team2, {
    # Get the choices based on selected category
    selected_choices <- filter(
      assets_df,
      display_name == input$trade_machine_team2
    ) |>
      pull(name_code)

    # Update the second selectizeInput with new choices
    updateSelectizeInput(
      session,
      "team2_assets",
      choices = selected_choices,
      selected = NULL
    )
  })

  # graded once per change of teams or assets, shared by the outputs below
  trade_valuation <- reactive({
    req(input$trade_machine_team1, input$trade_machine_team2)
    validate(need(
      input$trade_machine_team1 != input$trade_machine_team2,
      "Select two different teams."
    ))
    validate(need(
      length(input$team1_assets) + length(input$team2_assets) > 0,
      "Select the assets each team would send to grade the trade."
    ))
    grade_trade_wrapper(
      assets_df,
      roster_spot_value,
      input$trade_machine_team1,
      input$team1_assets,
      input$trade_machine_team2,
      input$team2_assets
    )
  })

  # the net difference in future value and in the upcoming season's value, and which team
  # each favors. A tile takes the favored team's color (its color in the chart below)
  output$trade_verdict <- renderUI({
    tv <- trade_valuation()
    tile <- function(what, value, favor) {
      even <- value < .05
      color <- team_colors()[[favor]]
      div(
        class = str_c("stat-tile large", if (even) " muted"),
        # team color border with a light tint of it (hex alpha 1a = 10%)
        style = if (!even) {
          str_c("border-left-color: ", color, "; background: ", color, "1a;")
        },
        div(class = "stat-label", what),
        div(
          class = "stat-value",
          if (even) {
            "Even"
          } else {
            format(round(value, 1), nsmall = 1, big.mark = ",")
          }
        ),
        div(
          class = "stat-detail",
          if (even) "neither team gains" else tagList("favors ", strong(favor))
        )
      )
    }
    div(
      class = "stat-grid",
      style = "margin-top: 0;",
      tile("Future value", tv$ov_value, tv$ov_favor),
      tile(str_c(tv$upcoming_label, " value"), tv$iv_value, tv$iv_favor)
    )
  })

  output$plot_trade_assets <- renderPlotly({
    graph_trade(
      trade_valuation()$team1,
      trade_valuation()$team2,
      trade_valuation()$upcoming_label
    )
  }) |>
    bindCache(trade_valuation())

  output$team1_trade_outlook_title <- renderUI({
    #table 1 title
    req(input$trade_machine_team1) # require input

    h3(str_c(input$trade_machine_team1, "'s Assets Received"))
  })

  # the assets a team receives, with the upcoming season's value named as in the tiles
  # ("Current Season Value", or "Next Season Value" in the offseason)
  trade_outlook_table <- function(assets) {
    assets |>
      select(-team) |>
      rename(
        !!str_c(trade_valuation()$upcoming_label, " value") := upcoming_year
      ) |>
      shiny_edit_tables() |>
      dt(page = 5)
  }

  output$team1_trade_outlook <- renderDT({
    trade_outlook_table(trade_valuation()$team1)
  })

  output$team2_trade_outlook_title <- renderUI({
    #table 2 title
    req(input$trade_machine_team2) # require input

    h3(str_c(input$trade_machine_team2, "'s Assets Received"))
  })

  output$team2_trade_outlook <- renderDT({
    trade_outlook_table(trade_valuation()$team2)
  })

  # Reactivity for Page 7

  # the four odds tables, by the names in odds_choices
  odds_tables <- list(
    champion = champion_odds,
    playoffs = playoff_odds,
    bye = bye_odds,
    n1_pick = n1_pick_odds
  )
  odds_label <- reactive(names(odds_choices)[odds_choices == input$odds_type])

  # the season choices follow the odds (#1 pick odds are by draft season); the selection
  # keeps its place in the list
  season_choices <- reactiveVal(setdiff(names(champion_odds), "team"))
  observeEvent(input$odds_type, {
    seasons <- setdiff(names(odds_tables[[input$odds_type]]), "team")
    position <- match(isolate(input$odds_season), season_choices())
    season_choices(seasons)
    updateSelectizeInput(
      session,
      "odds_season",
      choices = seasons,
      selected = seasons[min(coalesce(position, 1L), length(seasons))]
    )
  })

  output$odds_title <- renderUI({
    req(input$odds_type)
    h3(str_c(odds_label(), " Odds"))
  })

  output$odds_table <- renderDT({
    req(input$odds_type, input$odds_season)
    table <- odds_tables[[input$odds_type]] |>
      shiny_edit_tables() |>
      dt(page = 12, percent = TRUE)
    if (input$odds_season %in% names(odds_tables[[input$odds_type]])) {
      table <- table |>
        formatStyle(
          input$odds_season,
          backgroundColor = "#e8f1fc",
          fontWeight = "bold"
        )
    }
    table
  })

  output$odds_time_title <- renderUI({
    req(input$odds_type, input$odds_season)
    season_name <- if (input$odds_type == "n1_pick") {
      str_c(input$odds_season, " Draft")
    } else {
      input$odds_season
    }
    h5(str_c(season_name, " ", odds_label(), " Odds over Time"))
  })

  output$odds_time <- renderPlotly({
    req(input$odds_type, input$odds_season)
    plot_odds_time(
      odds_time,
      input$odds_type,
      as.numeric(input$odds_season),
      input$odds_highlight
    )
  }) |>
    bindCache(input$odds_type, input$odds_season, input$odds_highlight)

  output$finish_odds_title <- renderUI({
    req(input$standings_season)
    h3(str_c(input$standings_season, " Finish Odds"))
  })

  output$finish_odds <- renderDT({
    req(input$standings_season)
    finish_grid(finish_odds, as.numeric(input$standings_season))
  })

  # Reactivity for Page 8

  output$players_top_future_value <- renderDT({
    #table 1
    req(input$enter_position) #require input
    player_total_value |>
      top_future_value_player(input$enter_position) |>
      dt(page = 5)
  })

  output$future_value_over_time <- renderPlotly({
    # first plot
    req(input$enter_players) #require input
    future_value_time |> plot_over_time(input$enter_players)
  }) |>
    bindCache(input$enter_players)

  output$comparable_future_value <- renderPlotly({
    # first plot
    req(input$enter_player) #require input
    future_value_time |>
      comparable_players(player_total_value, input$enter_player)
  }) |>
    bindCache(input$enter_player)

  # Reactivity for Activity Rating

  output$activity_standings <- renderDT({
    req(input$activity_season)
    activity_standings_table(input$activity_season)
  })

  output$activity_rolling <- renderPlotly({
    plot_activity_rolling(input$activity_highlight)
  }) |>
    bindCache(input$activity_highlight)

  output$activity_grid_title <- renderUI({
    req(input$activity_season)
    str_c(input$activity_season, " Weekly Scores")
  })

  output$activity_grid <- renderDT({
    req(input$activity_season)
    activity_weekly_grid(input$activity_season)
  })

  output$activity_penalties_title <- renderUI({
    req(input$activity_season)
    str_c(input$activity_season, " Penalty Log")
  })

  output$activity_penalties <- renderDT({
    req(input$activity_season, input$activity_team)
    activity_penalty_table(input$activity_season, input$activity_team)
  })

  # Reactivity for Best Available

  output$best_available <- renderDT({
    req(input$best_position)
    best_available_table(input$best_position)
  })

  output$best_available_plot <- renderPlotly({
    req(input$best_position)
    plot_best_available(input$best_position)
  }) |>
    bindCache(input$best_position)

  # Reactivity for Current Matchups

  # the simulations matching the Playoff Machine picks (each simulation has a row per team)
  whatif_scenarios <- reactive({
    keep <- rep(TRUE, nrow(matchup_scenarios))
    for (g in whatif_games) {
      pick <- input[[str_c("whatif_", g)]]
      if (is.null(pick) || pick == "either") {
        next
      }
      a_won <- bitwAnd(matchup_scenarios$scenario, 2L^(g - 1)) > 0
      keep <- keep & (if (pick == "a") a_won else !a_won)
    }
    matchup_scenarios[keep, ]
  })

  output$whatif_note <- renderUI({
    n_total <- sum(matchup_scenarios$n) / nrow(users)
    n_match <- sum(whatif_scenarios()$n) / nrow(users)
    p(
      style = "margin-top: 0.75rem;",
      str_c(
        "Based on ",
        format(n_match, big.mark = ",", scientific = FALSE),
        " of ",
        format(n_total, big.mark = ",", scientific = FALSE),
        " simulations (",
        round(100 * n_match / n_total, 1),
        "%)."
      ),
      if (n_match > 0 && n_match < 2000) {
        " Few simulations have all of these results, so treat these odds as rough."
      }
    )
  })

  output$whatif_finish <- renderDT({
    df <- whatif_scenarios()
    n_match <- sum(df$n) / nrow(users)
    shiny::validate(shiny::need(
      n_match > 0,
      "No simulation had all of these results."
    ))

    # each scenario's simulations count with its weight, so this week's games are won at
    # the chances shown on the cards (Future Standings.R)
    df |>
      summarize(mass = sum(n * weight), .by = c(team, finish)) |>
      complete(
        team = users$display_name,
        finish = seq_len(nrow(users)),
        fill = list(mass = 0)
      ) |>
      mutate(probability = round(100 * mass / sum(mass) * nrow(users), 1)) |>
      transmute(
        season = current_matchups$season[1],
        team,
        finish,
        probability
      ) |>
      finish_grid(current_matchups$season[1])
  })

  observeEvent(input$whatif_clear, {
    for (g in whatif_games) {
      updateRadioButtons(session, str_c("whatif_", g), selected = "either")
    }
  })

  # Reactivity for Page 9

  output$elo_rankings <- renderPlotly({
    #first plot
    graph_elo(weekly_elo, input$elo_highlight)
  }) |>
    bindCache(input$elo_highlight)

  output$elo_win_prob <- renderDT({
    # text 1
    req(input$team1, input$team2)
    elos <- weekly_elo |> group_by(team) |> slice_max(date_hide)

    elo_win_probability(
      filter(elos, team == input$team1),
      filter(elos, team == input$team2)
    ) |>
      dt(page = 2, percent = "Win Probability")
  })

  output$total_success <- renderDT({
    table <- total_success |>
      shiny_edit_tables()
    # the week columns sort by when they happened (Team Rankings.R's hidden order columns)
    week_cols <- match(
      c("Peak Week", "Low Week", "Peak Order", "Low Order"),
      names(table)
    ) -
      1
    if (anyNA(week_cols)) {
      return(dt(table, page = 12))
    }
    dt(
      table,
      page = 12,
      options = list(
        columnDefs = list(
          list(targets = week_cols[1], orderData = week_cols[3]),
          list(targets = week_cols[2], orderData = week_cols[4]),
          list(targets = week_cols[3:4], visible = FALSE)
        )
      )
    )
  })

  output$future_assets <- renderPlotly({
    plot_future_assets(grab_team_assets_df)
  }) |>
    bindCache("future_assets")

  # Reactivity for Page 10

  output$matchups_title <- renderUI({
    #title
    req(input$matchups_team_name)
    h3(str_c(input$matchups_team_name, "'s Matchup Record"))
  })

  output$matchup_history <- renderDT({
    #table 1
    req(input$matchups_team_name, input$enter_round, input$team_seasons) #require input
    team_records_df |>
      team_matchup_record(
        input$matchups_team_name,
        input$enter_round,
        input$team_seasons,
        shiny = TRUE
      ) |>
      dt(page = 12, percent = "Win %")
  })

  # Reactivity for Page 11

  output$championship <- renderDT({
    # table 1
    championships_df |>
      shiny_edit_tables() |>
      dt(page = 12)
  })

  output$finalists <- renderDT({
    # table 2
    finals_df |>
      shiny_edit_tables() |>
      dt(page = 12)
  })

  output$playoffs <- renderDT({
    # table 3
    playoffs_df |>
      shiny_edit_tables() |>
      dt(page = 12)
  })

  output$most_wins <- renderDT({
    # table 4
    req(input$enter_round_history, input$enter_season_history)
    compute_most_wins(
      wins_df,
      input$enter_round_history,
      input$enter_season_history
    ) |>
      dt(page = 5, percent = "Win Percentage")
  })

  output$most_points <- renderDT({
    # table 5
    req(input$enter_round_history, input$enter_season_history)
    compute_total_points(
      wins_df,
      input$enter_round_history,
      input$enter_season_history
    ) |>
      dt(page = 5)
  })

  output$highest_team_game <- renderDT({
    # table 6
    req(input$enter_round_history, input$enter_season_history)
    highest_team_total(
      wins_df,
      input$enter_round_history,
      input$enter_season_history
    ) |>
      dt(page = 5)
  })

  output$player_highest_season <- renderDT({
    # table 7
    req(
      input$enter_round_history,
      input$enter_season_history,
      input$enter_position_history
    )
    compute_total_points_player(
      value_added,
      wins_df,
      input$enter_round_history,
      input$enter_season_history,
      input$enter_position_history
    ) |>
      dt(page = 5)
  })

  output$player_highest_va_season <- renderDT({
    # table 8
    req(
      input$enter_round_history,
      input$enter_season_history,
      input$enter_position_history
    )
    compute_value_added_player(
      value_added,
      wins_df,
      input$enter_round_history,
      input$enter_season_history,
      input$enter_position_history
    ) |>
      dt(page = 5)
  })

  output$player_best_game <- renderDT({
    # table 3
    req(
      input$enter_round_history,
      input$enter_season_history,
      input$enter_position_history
    )
    highest_player_total(
      value_added,
      wins_df,
      input$enter_round_history,
      input$enter_season_history,
      input$enter_position_history
    ) |>
      dt(page = 5)
  })

  # Reactivity for Page 12

  output$sva_fit <- renderPlotly({
    plot_sva_fit(toy_tva_plot_data)
  }) |>
    bindCache("sva_fit")

  output$ktc_fit <- renderPlotly({
    plot_ktc_fit(toy_ktc_plot_data)
  }) |>
    bindCache("ktc_fit")

  # rookie pick model fit, on the Modeling and Draft Grades pages
  draft_fit_chart <- function() {
    p <- draft_fit_plot |>
      ggplot(aes(x = pick_no)) +
      geom_point(aes(y = `Total Value`, text = paste0("Name: ", name))) +
      geom_line(aes(y = median), color = "cadetblue4") +
      geom_ribbon(
        aes(ymin = lower, ymax = upper),
        fill = "cadetblue3",
        alpha = .2
      ) +
      labs(x = "Draft Pick", y = "Total Value Added")

    as_plotly(p, tooltip = c("y", "text"))
  }

  output$draft_fit <- renderPlotly(draft_fit_chart()) |> bindCache("draft_fit")
  output$draft_fit_grades <- renderPlotly(draft_fit_chart()) |>
    bindCache("draft_fit")
}

# Run the App
# ggplot charts take the page's colors and fonts
thematic::thematic_shiny()
shinyApp(ui, server)
