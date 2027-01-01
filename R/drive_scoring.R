parse_start_yardline <- function(yardline, posteam, defteam) {
  yardline <- unlist(yardline, use.names = FALSE)
  posteam <- unlist(posteam, use.names = FALSE)
  defteam <- unlist(defteam, use.names = FALSE)
  cleaned <- trimws(yardline)
  number <- suppressWarnings(as.numeric(sub(".*[^0-9]", "", cleaned)))
  result <- rep(NA_real_, length(cleaned))

  result[cleaned == "50"] <- 50
  starting_team <- sub(" ([0-9]+)$", "", cleaned)
  own_side <- !is.na(starting_team) & !is.na(posteam) &
    starting_team == posteam
  opponent_side <- !is.na(starting_team) & !is.na(defteam) &
    starting_team == defteam
  result[own_side] <- 100 - number[own_side]
  result[opponent_side] <- number[opponent_side]

  result
}

load_regular_season_pbp <- function(seasons) {
  nflfastR::load_pbp(seasons) |>
    subset(season_type == "REG")
}

safe_max <- function(x) {
  if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
}

safe_min <- function(x) {
  if (all(is.na(x))) NA_real_ else min(x, na.rm = TRUE)
}

last_non_na <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) NA_character_ else tail(x, 1)
}

build_drive_table <- function(plays) {
  required_columns <- c(
    "game_id", "play_id", "season", "week", "posteam", "defteam",
    "drive", "drive_start_yard_line", "game_seconds_remaining",
    "half_seconds_remaining", "field_goal_attempt", "field_goal_result",
    "kick_distance", "extra_point_attempt", "extra_point_result",
    "special_teams_play", "td_team", "touchdown", "posteam_score",
    "defteam_score", "safety", "interception", "fumble_lost", "sack",
    "yards_gained", "roof", "weather"
  )
  missing_columns <- setdiff(required_columns, names(plays))
  if (length(missing_columns) > 0) {
    stop("Missing nflfastR columns: ", paste(missing_columns, collapse = ", "))
  }

  plays <- data.table::as.data.table(plays)
  plays <- plays[
    !is.na(drive) & !is.na(posteam) & !is.na(defteam)
  ]

  group_columns <- c(
    "game_id", "season", "week", "posteam", "defteam", "drive",
    "drive_start_yard_line", "drive_start_transition", "drive_end_transition",
    "drive_game_clock_start", "drive_ended_with_score", "drive_first_downs",
    "drive_play_count", "drive_yards_penalized", "drive_end_yard_line",
    "weather", "roof"
  )
  missing_group_columns <- setdiff(group_columns, names(plays))
  if (length(missing_group_columns) > 0) {
    stop(
      "Missing nflfastR drive columns: ",
      paste(missing_group_columns, collapse = ", ")
    )
  }

  drives <- plays[
    ,
    .(
      max_seconds_game = safe_max(game_seconds_remaining),
      max_seconds_half = safe_max(half_seconds_remaining),
      posteam_score_start = safe_min(posteam_score),
      defteam_score_start = safe_min(defteam_score),
      extra_point_att = sum(extra_point_attempt, na.rm = TRUE),
      extra_point_result = if (any(extra_point_attempt == 1, na.rm = TRUE)) {
        last_non_na(extra_point_result)
      } else {
        "none"
      },
      fg_att = sum(field_goal_attempt, na.rm = TRUE),
      fg_makes = sum(field_goal_result == "made", na.rm = TRUE),
      fg_distance = if (sum(field_goal_attempt, na.rm = TRUE) == 0) {
        NA_real_
      } else {
        safe_max(kick_distance[field_goal_attempt == 1])
      },
      safety = sum(safety[special_teams_play == 0], na.rm = TRUE),
      interceptions = sum(interception, na.rm = TRUE),
      fumbles_lost = sum(fumble_lost[special_teams_play == 0], na.rm = TRUE),
      sacks = sum(sack, na.rm = TRUE),
      offensive_tds = sum(
        touchdown == 1 &
          special_teams_play == 0 &
          td_team == posteam,
        na.rm = TRUE
      ),
      defensive_tds = sum(
        touchdown == 1 &
          special_teams_play == 0 &
          td_team == defteam,
        na.rm = TRUE
      ),
      special_teams_offensive_tds = sum(
        touchdown == 1 &
          special_teams_play == 1 &
          td_team == posteam,
        na.rm = TRUE
      ),
      special_teams_defensive_tds = sum(
        touchdown == 1 &
          special_teams_play == 1 &
          td_team == defteam,
        na.rm = TRUE
      ),
      yards_gained = sum(yards_gained, na.rm = TRUE)
    ),
    by = group_columns
  ]

  drives[, yards_to_endzone :=
    parse_start_yardline(drive_start_yard_line, posteam, defteam)]
  drives[, sec_capped := pmin(max_seconds_half, 350)]
  drives[, outdoors_ind := roof == "outdoors"]
  drives[, rain_ind := outdoors_ind &
    grepl("rain", weather, ignore.case = TRUE)]
  drives[, snow_ind := outdoors_ind &
    grepl("snow", weather, ignore.case = TRUE)]
  drives[, winning_late_ind := posteam_score_start > defteam_score_start &
    max_seconds_game < 180]
  drives[, within_fg := (defteam_score_start - posteam_score_start) %in% 0:3]
  drives[, fg_make_ind := fg_att == 1 & fg_makes == 1]

  drives
}

fit_scoring_models <- function(drives) {
  model_drives <- drives[
    !is.na(yards_to_endzone) &
      yards_to_endzone < 100 &
      is.finite(max_seconds_half) &
      is.finite(sec_capped)
  ]

  td_model <- glm(
    offensive_tds ~ log(yards_to_endzone) + poly(sec_capped, 2) +
      outdoors_ind + rain_ind + snow_ind + winning_late_ind + within_fg,
    data = model_drives,
    family = binomial()
  )

  fg_attempt_model <- glm(
    fg_att ~ poly(log(yards_to_endzone), 2) + poly(sec_capped, 2) +
      outdoors_ind + winning_late_ind + within_fg,
    data = model_drives,
    family = binomial()
  )

  fg_make_model <- glm(
    fg_make_ind ~ poly(yards_to_endzone, 2) + poly(sec_capped, 1) +
      outdoors_ind + snow_ind,
    data = model_drives[fg_att == 1],
    family = binomial()
  )

  list(
    td = td_model,
    fg_attempt = fg_attempt_model,
    fg_make = fg_make_model
  )
}

score_drives <- function(drives, models) {
  scored <- data.table::copy(drives)
  scored[, td_probability :=
    predict(models$td, newdata = scored, type = "response")]
  scored[, fg_attempt_probability :=
    predict(models$fg_attempt, newdata = scored, type = "response")]
  scored[, fg_make_probability :=
    predict(models$fg_make, newdata = scored, type = "response")]

  probability_sum <-
    scored[['td_probability']] + scored[['fg_attempt_probability']]
  scored[
    probability_sum > 0.99,
    fg_attempt_probability := 0.99 - td_probability
  ]

  scored
}

summarize_team_scoring <- function(drives) {
  game_team <- drives[
    !is.na(yards_to_endzone) & yards_to_endzone < 100,
    .(
      offensive_tds = sum(offensive_tds),
      fg_attempts = sum(fg_att),
      fg_makes = sum(fg_makes),
      interceptions = sum(interceptions),
      fumbles_lost = sum(fumbles_lost),
      sacks = sum(sacks),
      expected_offensive_tds = sum(td_probability),
      expected_fg_attempts = sum(fg_attempt_probability),
      expected_fg_makes = sum(fg_make_probability * fg_attempt_probability),
      actual_fg_makes = sum(fg_make_probability * fg_att),
      drives = .N
    ),
    by = .(game_id, season, posteam, defteam)
  ]

  offense <- game_team[
    ,
    .(
      offensive_tds = sum(offensive_tds),
      fg_attempts = sum(fg_attempts),
      fg_makes = sum(fg_makes),
      interceptions = sum(interceptions),
      fumbles_lost = sum(fumbles_lost),
      sacks = sum(sacks),
      expected_offensive_tds = sum(expected_offensive_tds),
      expected_fg_attempts = sum(expected_fg_attempts),
      expected_fg_makes = sum(expected_fg_makes),
      actual_fg_makes = sum(actual_fg_makes),
      drives = sum(drives)
    ),
    by = .(season, posteam)
  ]
  offense[, offense_points_over_expected :=
    7 * (offensive_tds - expected_offensive_tds) +
      3 * (actual_fg_makes - expected_fg_makes)]
  offense[, offense_points_over_expected_per_drive :=
    offense_points_over_expected / drives]

  defense <- game_team[
    ,
    .(
      points_allowed_tds = sum(offensive_tds),
      points_allowed_fg_makes = sum(fg_makes),
      defensive_interceptions = sum(interceptions),
      defensive_fumbles = sum(fumbles_lost),
      expected_points_allowed_tds = sum(expected_offensive_tds),
      expected_points_allowed_fg_makes = sum(expected_fg_makes),
      actual_points_allowed_fg_makes = sum(actual_fg_makes),
      drives_faced = sum(drives)
    ),
    by = .(season, defteam)
  ]
  defense[, defense_points_allowed_over_expected :=
    7 * (points_allowed_tds - expected_points_allowed_tds) +
      3 * (actual_points_allowed_fg_makes -
        expected_points_allowed_fg_makes)]
  defense[, defense_points_allowed_over_expected_per_drive :=
    defense_points_allowed_over_expected / drives_faced]
  teams <- merge(
    offense,
    defense,
    by.x = c("season", "posteam"),
    by.y = c("season", "defteam"),
    all.x = TRUE
  )
  data.table::setnames(teams, "posteam", "team")
  teams[, point_differential_over_expected :=
    offense_points_over_expected - defense_points_allowed_over_expected]
  teams[, point_differential_over_expected_per_drive :=
    point_differential_over_expected / drives]
  teams[, point_differential_over_expected_per_off_and_def_drive :=
    point_differential_over_expected / (drives + drives_faced)]
  teams <- teams[order(season, -point_differential_over_expected_per_off_and_def_drive)]
  teams[]
}

make_filterable_table <- function(
  data,
  id,
  label,
  round_columns = character(),
  conditional_columns = character(),
  default_year = "All",
  team_branding = NULL
) {
  seasons <- sort(unique(as.character(data[['season']])))
  teams <- sort(unique(as.character(data[['team']])))
  column_names <- names(data)

  team_branding_lookup <- function(team) {
    if (is.null(team_branding)) {
      return(NULL)
    }
    lookup_team <- if (team == "LA") "LAR" else team
    match_index <- match(lookup_team, team_branding[['team']])
    if (is.na(match_index)) {
      return(NULL)
    }
    team_branding[match_index, ]
  }

  option_items <- function(values, selected_value = "All") {
    lapply(values, function(value) {
      htmltools::tags$option(
        value = value,
        selected = if (identical(value, selected_value)) NA else NULL,
        value
      )
    })
  }

  team_option_items <- function(values) {
    lapply(values, function(value) {
      branding <- team_branding_lookup(value)
      label_value <- if (is.null(branding)) value else branding[['short_name']]
      htmltools::tags$option(value = value, label_value)
    })
  }

  table_rows <- lapply(seq_len(nrow(data)), function(row_index) {
    row_values <- unlist(
      data[row_index, column_names, with = FALSE],
      use.names = FALSE
    )
    row_values <- vapply(
      seq_along(row_values),
      function(column_index) {
        value <- row_values[[column_index]]
        if (is.na(value)) {
          ""
        } else if (column_names[[column_index]] %in% round_columns) {
          sprintf("%.2f", as.numeric(value))
        } else {
          as.character(value)
        }
      },
      character(1)
    )

    htmltools::tags$tr(
      `data-season` = as.character(data[['season']][[row_index]]),
      `data-team` = as.character(data[['team']][[row_index]]),
      lapply(seq_along(row_values), function(column_index) {
        column_name <- column_names[[column_index]]
        cell_class <- NULL
        cell_style <- NULL
        displayed_value <- row_values[[column_index]]
        if (column_name == "team") {
          branding <- team_branding_lookup(displayed_value)
          if (!is.null(branding)) {
            displayed_value <- branding[['short_name']]
            cell_style <- sprintf(
              "background:#%s;color:#%s;font-family:Arial,sans-serif;font-size:0.78rem;font-weight:800;letter-spacing:0.025em;",
              branding[['background']],
              branding[['text']]
            )
          }
        }
        if (column_name %in% names(conditional_columns)) {
          numeric_value <- suppressWarnings(as.numeric(
            data[row_index, column_name, with = FALSE][[1]]
          ))
          if (is.finite(numeric_value) && numeric_value != 0) {
            direction <- conditional_columns[[column_name]]
            favorable <- if (direction == "higher") {
              numeric_value > 0
            } else {
              numeric_value < 0
            }
            cell_class <- if (favorable) "metric-good" else "metric-bad"
          }
        }
        htmltools::tags$td(
          class = cell_class,
          style = cell_style,
          displayed_value
        )
      })
    )
  })

  year_id <- paste0(id, "-year")
  team_id <- paste0(id, "-team")
  sort_id <- paste0(id, "-sort")
  direction_id <- paste0(id, "-direction")
  script_id <- paste0(id, "-script")
  script <- sprintf(
    paste0(
      "(function() {",
      "const shell = document.getElementById('%s');",
      "const year = document.getElementById('%s');",
      "const team = document.getElementById('%s');",
      "const sort = document.getElementById('%s');",
      "const direction = document.getElementById('%s');",
      "const tbody = shell.querySelector('tbody');",
      "function sortRows() {",
      "  const column = Number(sort.value);",
      "  const multiplier = direction.value === 'desc' ? -1 : 1;",
      "  Array.from(tbody.querySelectorAll('tr')).sort(function(a, b) {",
      "    const aValue = a.cells[column].textContent.trim();",
      "    const bValue = b.cells[column].textContent.trim();",
      "    const aNumber = Number(aValue);",
      "    const bNumber = Number(bValue);",
      "    const comparison = Number.isFinite(aNumber) && Number.isFinite(bNumber) && aValue !== '' && bValue !== ''",
      "      ? aNumber - bNumber",
      "      : aValue.localeCompare(bValue);",
      "    return comparison * multiplier;",
      "  }).forEach(function(row) { tbody.appendChild(row); });",
      "}",
      "function update() {",
      "  shell.querySelectorAll('tbody tr').forEach(function(row) {",
      "    const yearMatch = year.value === 'All' || row.dataset.season === year.value;",
      "    const teamMatch = team.value === 'All' || row.dataset.team === team.value;",
      "    row.hidden = !(yearMatch && teamMatch);",
      "  });",
      "}",
      "sort.addEventListener('change', sortRows);",
      "direction.addEventListener('change', sortRows);",
      "year.addEventListener('change', update);",
      "team.addEventListener('change', update);",
      "update();",
      "}());"
    ),
    paste0(id, "-shell"),
    year_id,
    team_id,
    sort_id,
    direction_id
  )

  htmltools::browsable(htmltools::div(
    id = paste0(id, "-shell"),
    class = "filter-table-shell",
    htmltools::tags$div(
      class = "table-filter",
      htmltools::tags$strong(label),
      htmltools::tags$label(
        `for` = year_id,
        "Year",
        htmltools::tags$select(
          id = year_id,
          option_items(c("All", seasons), as.character(default_year))
        )
      ),
      htmltools::tags$label(
        `for` = team_id,
        "Team",
        htmltools::tags$select(
          id = team_id,
          htmltools::tags$option(value = "All", "All"),
          team_option_items(teams)
        )
      ),
      htmltools::tags$label(
        `for` = sort_id,
        "Sort",
        htmltools::tags$select(
          id = sort_id,
          lapply(seq_along(column_names), function(column_index) {
            htmltools::tags$option(
              value = column_index - 1,
              column_names[[column_index]]
            )
          })
        )
      ),
      htmltools::tags$label(
        `for` = direction_id,
        "Direction",
        htmltools::tags$select(
          id = direction_id,
          htmltools::tags$option(value = "asc", "Ascending"),
          htmltools::tags$option(value = "desc", "Descending")
        )
      )
    ),
    htmltools::tags$table(
      id = id,
      class = "filter-table",
      htmltools::tags$thead(htmltools::tags$tr(
        lapply(column_names, htmltools::tags$th)
      )),
      htmltools::tags$tbody(table_rows)
    ),
    htmltools::tags$script(
      id = script_id,
      htmltools::HTML(script)
    )
  ))
}

run_drive_scoring_analysis <- function(seasons = 2023:2025) {
  plays <- load_regular_season_pbp(seasons)
  drives <- build_drive_table(plays)
  models <- fit_scoring_models(drives)
  scored_drives <- score_drives(drives, models)
  team_results <- summarize_team_scoring(scored_drives)

  list(
    plays = plays,
    drives = scored_drives,
    models = models,
    team_results = team_results
  )
}
