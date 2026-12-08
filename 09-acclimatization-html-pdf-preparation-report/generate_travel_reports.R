# =============================================================================
# TRAVEL READINESS REPORTS
# =============================================================================


# =============================================================================
# 1. SETUP
# =============================================================================

packages <- c("readxl", "dplyr", "base64enc")
missing  <- packages[!packages %in% rownames(installed.packages())]
if (length(missing) > 0) install.packages(missing)
library(readxl)
library(dplyr)

# Work in the folder this script is saved in (RStudio)
if (interactive() && requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
  script_path <- rstudioapi::getActiveDocumentContext()$path
  if (nzchar(script_path)) setwd(dirname(script_path))
}

DATA_FILE     <- "soccer_travel_data.xlsx"
TEMPLATE_FILE <- "travel_report_template.html"
LOGO_FILE     <- "team_logo.png"
OUT_DIR       <- "Travel_Reports"
MAKE_PDF      <- TRUE

# Settings you may want to change
BASELINE_DAYS <- c(-21, -10)  # days before the game used as each player's "normal"
AWAY_BED      <- 22.75        # lights out on the trip (10:45 PM)
AWAY_WAKE     <- 7.25         # wake time on the trip (7:15 AM)
AMBER_Z       <- -1.0         # status cut-offs (z-score vs own normal)
RED_Z         <- -1.5

dir.create(OUT_DIR, showWarnings = FALSE)


# =============================================================================
# 2. SMALL HELPERS
# =============================================================================

# Column names -> snake_case ("Total Sleep Time (min)" -> total_sleep_time_min)
snake <- function(x) {
  x <- tolower(x)
  x <- gsub("%", "pct", x, fixed = TRUE)
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_|_$", "", x)
}

read_sheet <- function(sheet) {
  d <- read_excel(DATA_FILE, sheet = sheet)
  names(d) <- snake(names(d))
  d
}

# Excel time (or "HH:MM" text) -> decimal hours, e.g. 7:15 -> 7.25
to_hours <- function(x) {
  if (inherits(x, "POSIXt")) {
    return(as.numeric(format(x, "%H", tz = "UTC")) + as.numeric(format(x, "%M", tz = "UTC")) / 60)
  }
  x <- as.character(x)
  out <- rep(NA_real_, length(x))
  ok <- !is.na(x) & grepl("^[0-9]{1,2}:[0-9]{2}", x)
  parts <- strsplit(x[ok], ":")
  out[ok] <- sapply(parts, function(p) as.numeric(p[1]) + as.numeric(p[2]) / 60)
  out
}

# 7.25 -> "7:15 AM"
clock <- function(h) {
  if (length(h) == 0 || is.na(h)) return("")
  h <- h %% 24
  H <- floor(h + 1e-9)
  M <- round((h - H) * 60)
  if (M == 60) { H <- (H + 1) %% 24; M <- 0 }
  sprintf("%d:%02d %s", ifelse(H %% 12 == 0, 12, H %% 12), M, ifelse(H < 12, "AM", "PM"))
}

day_name <- function(d) format(d, "%a %d %b")              # "Sat 10 Oct"
num      <- function(x, digits = 0) ifelse(is.na(x), "-", formatC(x, format = "f", digits = digits))
liters   <- function(ml) formatC(ml / 1000, format = "f", digits = 1)
mean_na  <- function(x) if (all(is.na(x))) NA else mean(x, na.rm = TRUE)


# =============================================================================
# 3. READ THE WORKBOOK
# =============================================================================

games <- read_sheet("Games") %>%
  mutate(game_date        = as.Date(game_date),
         depart_date      = as.Date(depart_date),
         arrive_date      = as.Date(arrive_date),
         return_arrive_date = as.Date(return_arrive_date),
         kickoff          = to_hours(kickoff_local),
         depart_time      = to_hours(depart_time_home),
         arrive_time      = to_hours(arrive_time_local),
         time_diff        = utc_offset_h - home_utc_offset_h)

schedule <- read_sheet("Schedule") %>%
  mutate(date = as.Date(date), start = to_hours(session_start_local),
         heat_prep = ifelse(is.na(heat_prep), "", heat_prep))

players <- read_sheet("Demographics") %>%
  mutate(bed = to_hours(habitual_bedtime), wake = to_hours(habitual_wake_time),
         contraception = ifelse(is.na(contraception), "None", contraception)) %>%
  arrange(name)

sleep <- read_sheet("Sleep") %>%
  mutate(date = as.Date(date),
         tried = to_hours(time_tried_to_sleep), woke = to_hours(final_wake_time),
         tst = ((woke - tried) %% 24) * 60 - time_to_fall_asleep_min - time_awake_during_night_min) %>%
  select(name, date, tst, sol = time_to_fall_asleep_min, woke)

wellness <- read_sheet("Wellness") %>%
  mutate(date = as.Date(date),
         hooper = sleep_quality_1_5 + fatigue_1_5 + stress_1_5 + muscle_soreness_1_5 + mood_1_5) %>%
  select(name, date, hooper, fatigue = fatigue_1_5, jet_lag = jet_lag_0_10)

hydration <- read_sheet("Hydration") %>%
  mutate(date = as.Date(date)) %>%
  select(name, date, mx3 = mx3_saliva_osmolality_mosm, body_mass = body_mass_kg)

cycle <- read_sheet("Menstrual") %>%
  mutate(date = as.Date(date)) %>%
  mutate(cycle_day = suppressWarnings(as.numeric(cycle_day_pill_day))) %>%
  select(name, date, cycle_day, symptoms, affected = affected_training)

warmup <- read_sheet("GPS") %>%
  filter(session_type == "Warm-up") %>%
  mutate(date = as.Date(session_date)) %>%
  group_by(name = player_name, date) %>%
  summarise(warmup_hr = mean(avg_heart_rate_bpm), .groups = "drop")

cmj <- read_sheet("CMJ") %>%
  mutate(date = as.Date(date)) %>%
  group_by(name, date) %>%
  summarise(jump = max(jump_height_m) * 100, .groups = "drop")      # best trial, cm

# One row per player per day with everything joined
daily <- sleep %>%
  full_join(wellness,  by = c("name", "date")) %>%
  full_join(hydration, by = c("name", "date")) %>%
  full_join(cycle,     by = c("name", "date")) %>%
  full_join(warmup,    by = c("name", "date")) %>%
  full_join(cmj,       by = c("name", "date")) %>%
  left_join(schedule %>% select(date, heat_prep), by = "date") %>%
  mutate(hot_session = grepl("Afternoon", heat_prep))


# =============================================================================
# 4. MENU: PICK GAME, STAGE AND REPORT
# =============================================================================

STAGES <- c(prep = "Prep", week = "One week out", travel = "Travel day",
            arrival = "Arrival", gameday = "Game day", recovery = "Recovery")

ask <- function(prompt, n) {
  if (!interactive()) return(1)
  choice <- suppressWarnings(as.integer(readline(prompt)))
  if (is.na(choice) || choice < 1 || choice > n) stop("Pick a number from the list.")
  choice
}

cat("\nGAMES\n")
for (i in seq_len(nrow(games))) {
  cat(sprintf("%d = %s  %s vs %s (%s)\n", i, games$game_id[i], format(games$game_date[i], "%d %b %Y"),
              games$opponent[i], games$city[i]))
}
game <- games[ask("Pick a game: ", nrow(games)), ]

cat("\nSTAGES\n")
for (i in seq_along(STAGES)) cat(sprintf("%d = %s\n", i, STAGES[i]))
stage <- names(STAGES)[ask("Pick a stage: ", length(STAGES))]


# =============================================================================
# 5. GAME TIMELINE (days are counted from game day: -1 = day before)
# =============================================================================

game_date <- game$game_date
away      <- !is.na(game$depart_date)
day_of    <- function(d) as.numeric(d - game_date)
date_of   <- function(day) game_date + day

dep_day  <- if (away) day_of(game$depart_date) else NA
arr_day  <- if (away) day_of(game$arrive_date) else NA
home_day <- if (away && !is.na(game$return_arrive_date)) day_of(game$return_arrive_date) else NA
zones    <- abs(game$time_diff)
east     <- game$time_diff > 0
jet_lag_trip <- away && zones >= 3

if (!away && stage %in% c("travel", "arrival")) stop("This is a home game: there is no travel or arrival stage.")

daily <- daily %>% mutate(day = day_of(date))

# Report day and the days the plan covers, for each stage
report_day <- switch(stage,
  prep     = -14,
  week     = -7,
  travel   = dep_day,
  arrival  = arr_day + 1,
  gameday  = 0,
  recovery = if (away) home_day + 1 else 1)
plan_days <- switch(stage,
  prep     = -14:-8,
  week     = if (away) -7:dep_day else -7:-1,
  travel   = dep_day:arr_day,
  arrival  = arr_day:-1,
  gameday  = 0:1,
  recovery = report_day:(report_day + 2))
report_date <- date_of(report_day)

where_on <- function(day) {
  if (!away) return("home")
  if (day == dep_day || (!is.na(home_day) && day == home_day)) return("travel")
  if (day > dep_day && (is.na(home_day) || day < home_day)) return("away")
  "home"
}

day_label <- function(day) {
  if (day == 0) return("Game day")
  if (away && day == dep_day) return("Travel day")
  if (away && day == arr_day) return(paste("Arrive", game$city))
  if (away && !is.na(home_day) && day == home_day) return("Fly home")
  if (day == -1) return("Day before game")
  if (day < 0) return(paste(-day, "days to game"))
  if (day == 1) return("Day after game")
  paste(day, "days after game")
}

# Players on the trip: anyone with data on or after travel (home game: everyone)
on_trip <- if (away) unique(daily$name[daily$day >= dep_day & !is.na(daily$hooper)]) else players$name


# =============================================================================
# 6. EACH PLAYER'S NORMAL (BASELINE) AND STATUS
# =============================================================================

baseline <- daily %>%
  filter(day >= BASELINE_DAYS[1], day <= BASELINE_DAYS[2]) %>%
  group_by(name) %>%
  summarise(tst_m = mean_na(tst),    tst_s = sd(tst, na.rm = TRUE),
            hoop_m = mean_na(hooper), hoop_s = sd(hooper, na.rm = TRUE),
            mx3_m = mean_na(mx3),    mx3_s = sd(mx3, na.rm = TRUE),
            jump_m = mean_na(jump),  jump_s = sd(jump, na.rm = TRUE),
            wu_m = mean_na(warmup_hr[!hot_session]), wu_s = sd(warmup_hr[!hot_session], na.rm = TRUE),
            wake_m = mean_na(woke), .groups = "drop") %>%
  # smallest SD allowed (about normal day-to-day noise) so tiny changes don't look big
  mutate(tst_s = pmax(tst_s, 20, na.rm = TRUE), hoop_s = pmax(hoop_s, 1.5, na.rm = TRUE),
         mx3_s = pmax(mx3_s, 10, na.rm = TRUE), jump_s = pmax(jump_s, 0.8, na.rm = TRUE),
         wu_s  = pmax(wu_s, 3, na.rm = TRUE))

daily <- daily %>%
  left_join(baseline, by = "name") %>%
  mutate(z_tst = (tst - tst_m) / tst_s,
         z_hoop = (hooper - hoop_m) / hoop_s,
         z_mx3 = -(mx3 - mx3_m) / mx3_s,
         z_jump = (jump - jump_m) / jump_s,
         readiness = rowMeans(cbind(z_tst, z_hoop, z_mx3, z_jump), na.rm = TRUE),
         readiness = ifelse(is.nan(readiness), NA, pmax(-3, pmin(3, readiness))))

# A player's value on a day (falls back to the day before if missing)
value_on <- function(player, col, d) {
  x <- daily[daily$name == player & daily$day %in% c(d - 1, d) & !is.na(daily[[col]]), ]
  if (nrow(x) == 0) return(NA)
  x[[col]][which.max(x$day)]
}

# Status. Around travel almost everyone drops below their home normal, so on
# travel/arrival/game day each player is compared with the team's dip instead.
team_compare <- stage %in% c("travel", "arrival", "gameday")

status_of <- function(player) {
  severe <- identical(value_on(player, "affected", report_day), "Severe")
  z <- value_on(player, "readiness", report_day)
  if (severe) return(list(tone = "red", badge = "CHECK IN", group = "Medical review"))
  if (is.na(z)) return(list(tone = "grey", badge = "NO DATA", group = "No data"))
  if (team_compare) {
    team_mid <- median(sapply(on_trip, function(p) value_on(p, "readiness", report_day)), na.rm = TRUE)
    if (isTRUE(z - team_mid <= -0.45)) return(list(tone = "amber", badge = "CHECK IN", group = "Slower than team"))
    return(list(tone = "green", badge = "ADAPTING", group = "Adapting as expected"))
  }
  if (z <= RED_Z)   return(list(tone = "red",   badge = "CHECK IN", group = "Below normal"))
  if (z <= AMBER_Z) return(list(tone = "amber", badge = "WATCH",    group = "A little below normal"))
  list(tone = "green", badge = "ON TRACK", group = "On track")
}


# =============================================================================
# 7. BODY CLOCK AND LIGHT (away games 3+ time zones only)
# =============================================================================
# Going east the body clock catches up about 1 h a day (a bit
# faster for morning types, slower for evening types); going west about 1.5 h.
# Core body temperature is lowest about 2.5 h before habitual wake time. Light
# after that low point moves the clock earlier; light before it moves it later.

shift_rate <- function(chronotype, going_east) {
  if (!going_east) return(1.5)
  switch(chronotype, Morning = 1.15, Evening = 0.85, 1.0)
}

# Hours the body clock is out of step with local time on a given day
# (positive = behind local time, negative = ahead of it)
clock_gap <- function(player, day) {
  if (!jet_lag_trip) return(0)
  p <- players[players$name == player, ]
  b <- baseline[baseline$name == player, ]
  # earlier-bedtime nights before an eastbound flight: count 60% of the wake-time shift
  pre <- 0
  if (east && nrow(b) > 0) {
    shift_wake <- daily$woke[daily$name == player & daily$day %in% (dep_day - 2):dep_day]
    pre_raw <- 0.6 * (b$wake_m - mean_na(shift_wake))
    if (!is.na(pre_raw)) pre <- min(2, max(0, pre_raw))
  }
  out_rate <- shift_rate(p$chronotype, east)
  if (day < arr_day) return(0)
  if (is.na(home_day) || day < home_day) {
    left <- max(0, zones - pre - 0.3 - out_rate * (day - arr_day))
    return(if (east) left else -left)
  }
  # back home: the clock is now off by however much it had adjusted
  adjusted <- zones - max(0, zones - pre - 0.3 - out_rate * (home_day - 1 - arr_day))
  left <- max(0, adjusted - 0.5 - shift_rate(p$chronotype, !east) * (day - home_day))
  if (east) -left else left
}

# Bright-light and keep-light-low windows for a day (local clock)
light_windows <- function(player, day, wake, bed) {
  gap <- clock_gap(player, day)
  p <- players[players$name == player, ]
  low_point <- (p$wake - 2.5 + gap) %% 24
  if (abs(gap) < 0.75) {
    return(list(gap = gap, seek = c(wake, wake + 2), avoid = NULL,
                text = "Daylight in the morning; dim lights an hour before bed."))
  }
  if (gap > 0) {   # behind local time: need an earlier clock
    if (low_point > wake + 0.25 && low_point < 16) {
      seek  <- c(low_point, min(low_point + 4, bed - 1))
      avoid <- c(wake, low_point)
      text  <- sprintf("Sunglasses and indoors until %s. Bright light %s-%s (20-30 min outside in shade, rest by a window).",
                       clock(low_point), clock(seek[1]), clock(seek[2]))
    } else {
      seek <- c(wake, wake + 3); avoid <- NULL
      text <- sprintf("Bright light as soon as you wake, %s-%s.", clock(seek[1]), clock(seek[2]))
    }
  } else {         # ahead of local time: need a later clock
    seek  <- c(bed - 4, bed - 0.5); avoid <- c(wake, wake + 2)
    text  <- sprintf("Keep mornings dim until %s. Bright light in the evening, %s-%s.",
                     clock(avoid[2]), clock(seek[1]), clock(seek[2]))
  }
  list(gap = gap, seek = seek, avoid = avoid, text = text)
}


# =============================================================================
# 8. DAILY TARGETS (general, evidence-based starting points)
# =============================================================================
# Fluids: ~35-40 ml/kg/day as a base, more in heat to cover sweat losses;
# 5-7 ml/kg 2-4 h before training; 1.25-1.5 L per kg lost afterwards;
# sodium (electrolyte drinks, salty food) helps hold on to fluid in the heat.

fluid_range <- function(day) {
  sched <- schedule[schedule$date == date_of(day), ]
  hot_trip <- where_on(day) == "away" && !is.na(game$expected_wbgt_c) && game$expected_wbgt_c >= 25
  heat_prep <- nrow(sched) > 0 && sched$heat_prep != ""
  training <- nrow(sched) > 0 && !is.na(sched$start)
  if (hot_trip)       return(c(55, 60))
  if (heat_prep)      return(c(45, 50))
  if (training)       return(c(40, 45))
  c(35, 40)
}

sleep_times <- function(player, day) {
  p <- players[players$name == player, ]
  w <- where_on(day)
  bed <- p$bed; wake <- p$wake
  if (w == "away") { bed <- AWAY_BED; wake <- AWAY_WAKE }
  if (day == 0) bed <- game$kickoff + 4.5                         # late game night
  if (jet_lag_trip && east && day %in% (dep_day - 3):(dep_day - 1)) {   # shift earlier before flying east
    k <- day - (dep_day - 4)
    bed <- p$bed - 0.75 * k; wake <- p$wake - 0.75 * k
  }
  c(bed = bed %% 24, wake = wake %% 24)
}

session_on <- function(day) {
  s <- schedule[schedule$date == date_of(day), ]
  if (nrow(s) == 0 || is.na(s$start)) return(list(start = NA, text = if (nrow(s)) s$session_plan else ""))
  label <- tolower(sub("Training - ", "", s$session_plan))
  list(start = s$start, text = paste(clock(s$start), label))
}


# =============================================================================
# 9. HTML BUILDING BLOCKS
# =============================================================================

logo_html <- if (file.exists(LOGO_FILE)) {
  paste0('<img class="logo" src="data:image/png;base64,', base64enc::base64encode(LOGO_FILE), '">')
} else {
  '<div class="logo logo-ph">TEAM<br>LOGO</div>'
}

header_html <- function(name, meta, title, sub) {
  sprintf('<div class="hdr">%s<div><h1>%s</h1><div class="meta">%s</div></div><div class="title"><b>%s</b><span>%s</span></div></div>',
          logo_html, name, meta, title, sub)
}

game_line <- sprintf("vs %s &middot; %s<br>Kickoff %s %s%s", game$opponent, format(game_date, "%a %d %b"),
                     clock(game$kickoff), game$city,
                     if (away && zones > 0) sprintf(" (%s home)", clock(game$kickoff - game$time_diff)) else "")

status_html <- function(st, text) {
  sprintf('<div class="status tone-%s"><span class="badge">%s</span><div class="txt">%s</div><div class="game">%s</div></div>',
          st$tone, st$badge, text, game_line)
}

goals_html <- function(goals) {
  paste0('<h2>Main goals</h2><div class="goals">',
         paste(sprintf("<div><b>%s</b>%s</div>", goals[, 1], goals[, 2]), collapse = ""), "</div>")
}

# 24-hour bar: segments is a data frame with kind, from, to (hours)
strip_svg <- function(segs) {
  colours <- c(sleep = "#0B2341", avoid = "#8A94A3", seek = "#F7923A", train = "#1FB5C1", fly = "#E7B9CC")
  w <- 150
  out <- sprintf('<svg viewBox="0 0 %d 26" class="strip"><rect x="0" y="2" width="%d" height="16" rx="3" fill="#F1F4F7"/>', w, w)
  for (i in seq_len(nrow(segs))) {
    a <- segs$from[i]; b <- segs$to[i]
    if (is.na(a) || is.na(b) || b <= a) next
    tall <- segs$kind[i] %in% c("sleep", "fly")
    out <- paste0(out, sprintf('<rect x="%.1f" y="%d" width="%.1f" height="%d" rx="2" fill="%s"/>',
                               a / 24 * w, ifelse(tall, 2, 6), (b - a) / 24 * w, ifelse(tall, 16, 8), colours[segs$kind[i]]))
  }
  paste0(out, '<text x="2" y="25" class="ax">12a</text><text x="37" y="25" class="ax">6a</text>',
         '<text x="73" y="25" class="ax">12p</text><text x="110" y="25" class="ax">6p</text>',
         '<text x="148" y="25" class="ax" text-anchor="end">12a</text></svg>')
}

strip_key <- paste0('<div class="key"><span><i style="background:#0B2341"></i>Sleep</span>',
                    '<span><i style="background:#8A94A3"></i>Sunglasses / indoors</span>',
                    '<span><i style="background:#F7923A"></i>Bright light</span>',
                    '<span><i style="background:#1FB5C1"></i>Training</span>',
                    '<span><i style="background:#E7B9CC"></i>Flight</span></div>')

table_html <- function(header, rows) {
  paste0('<table class="plan"><tr>', paste0("<th>", header, "</th>", collapse = ""), "</tr>",
         paste0("<tr>", sapply(rows, function(r) paste0("<td>", r, "</td>", collapse = "")), "</tr>", collapse = ""),
         "</table>")
}

# Small trend line with the player's normal range shaded
spark_svg <- function(values, normal, spread, colour) {
  w <- 210; h <- 44
  v <- values[!is.na(values)]
  if (length(v) == 0) return("")
  lo <- min(c(v, normal - spread)); hi <- max(c(v, normal + spread)); pad <- (hi - lo) * 0.12 + 1e-6
  lo <- lo - pad; hi <- hi + pad
  x <- function(i) 6 + (i - 1) * (w - 12) / max(1, length(values) - 1)
  y <- function(val) 4 + (hi - val) / (hi - lo) * (h - 14)
  ok <- which(!is.na(values))
  pts <- paste(sprintf("%.1f,%.1f", x(ok), y(values[ok])), collapse = " ")
  sprintf(paste0('<svg viewBox="0 0 %d %d" class="spark"><rect x="0" y="%.1f" width="%d" height="%.1f" fill="#D9F1F3"/>',
                 '<polyline fill="none" stroke="%s" stroke-width="2" points="%s"/>',
                 '<circle cx="%.1f" cy="%.1f" r="3.4" fill="%s"/>',
                 '<text x="4" y="%d" class="ax">2 weeks ago</text><text x="%d" y="%d" class="ax" text-anchor="end">Today</text></svg>'),
          w, h, y(normal + spread), w, y(normal - spread) - y(normal + spread), colour, pts,
          x(max(ok)), y(values[max(ok)]), colour, h - 1, w - 4, h - 1)
}

tile_html <- function(title, value, unit, normal_text, note, svg, tone) {
  sprintf('<div class="tile %s"><div class="t-head">%s</div><div class="t-val">%s<small>%s</small></div><div class="t-norm">%s</div>%s<div class="t-note">%s</div></div>',
          tone, title, value, unit, normal_text, svg, note)
}

tone_of <- function(z) ifelse(is.na(z), "grey", ifelse(z <= RED_Z, "red", ifelse(z <= AMBER_Z, "amber", "green")))

checks_html <- function(items, days) {
  head <- paste0("<tr><th></th>", paste0("<th>", format(date_of(days), "%a %d"), "</th>", collapse = ""), "</tr>")
  body <- paste0("<tr><td>", items, "</td>", strrep("<td><span class='box'></span></td>", length(days)), "</tr>", collapse = "")
  paste0('<h2>Daily check-off</h2><table class="chk">', head, body, "</table>")
}

caveat_html <- function(text) sprintf('<div class="cav">%s</div>', text)


# =============================================================================
# 10. ATHLETE REPORT
# =============================================================================

athlete_page <- function(player) {
  p  <- players[players$name == player, ]
  b  <- baseline[baseline$name == player, ]
  if (nrow(b) == 0) b <- baseline[NA_integer_, ]    # no baseline yet: blanks
  st <- status_of(player)
  kg <- value_on(player, "body_mass", report_day)
  if (is.na(kg)) kg <- p$weight_kg
  show_light <- jet_lag_trip && stage != "prep"

  # ---- plan rows, one per day ----
  rows <- list()
  for (d in plan_days) {
    sl    <- sleep_times(player, d)
    bed   <- sl[["bed"]]
    wake  <- sl[["wake"]]
    ses   <- session_on(d)
    fl    <- fluid_range(d) * kg
    hot   <- fluid_range(d)[1] >= 45
    w     <- where_on(d)
    sched <- schedule[schedule$date == date_of(d), ]

    sleep_txt <- sprintf("Bed %s, up %s.", clock(bed), clock(wake))
    if (jet_lag_trip && east && d %in% (dep_day - 3):(dep_day - 1)) sleep_txt <- paste(sleep_txt, "45 min earlier than the night before.")
    if (w == "away" && d < 0) sleep_txt <- paste(sleep_txt, "Nap 30 min max, before 3:00 PM.")
    drink_txt <- sprintf("%s-%s L today.", liters(fl[1]), liters(fl[2]))
    if (!is.na(ses$start)) drink_txt <- paste(drink_txt, sprintf("%d-%d ml 2-4 h before training.", round(kg * 5, -1), round(kg * 7, -1)))
    if (hot) drink_txt <- paste(drink_txt, "Electrolyte drink before, during and after training.")
    train_txt <- ses$text
    if (nrow(sched) > 0 && sched$heat_prep != "") train_txt <- paste0(train_txt, ". <b>", sched$heat_prep, "</b>")

    tip <- ""
    if (w == "away" && d < 0) tip <- "Caffeine only before noon. Salt your meals."
    if (jet_lag_trip && east && d %in% (dep_day - 3):(dep_day - 1)) tip <- "Bright light right after waking; dim screens in the evening."
    if (d == -1) tip <- "Lay out kit and your game-day fluid plan."
    if (d == 0) tip <- sprintf("Pre-game meal around %s. Recovery meal and %s-%s L per kg lost after the game.", clock(game$kickoff - 3.5), "1.25", "1.5")

    # travel days
    if (away && d == dep_day) {
      fly_dest <- (game$depart_time + game$time_diff) %% 24
      train_txt <- sprintf("Depart %s. Set your watch to %s time when you board.", clock(game$depart_time), game$city)
      sleep_txt <- if (jet_lag_trip) sprintf("Sleep on the plane during %s night (about 10:30 PM-6:30 AM %s time).", game$city, game$city) else "Normal bedtime."
      drink_txt <- "About 250 ml per hour awake on the plane; electrolyte drink with meals. Little or no caffeine."
      tip <- "Eye mask and earplugs. Walk the aisle every 1-2 h. Eat on destination meal times."
    }
    if (away && d == arr_day) {
      train_txt <- sprintf("Land %s. Light walk and stretch in the evening.", clock(game$arrive_time))
      drink_txt <- sprintf("500 ml electrolyte drink in the first hour after landing, then %s L by bed.", liters(fl[1] * 0.5))
      tip <- sprintf("No naps after landing. Dinner on %s time.", game$city)
    }
    if (away && !is.na(home_day) && d == home_day) {
      train_txt <- "Travel home."; tip <- "Stay awake on the flight as much as you can; sleep at home bedtime."
    }

    light_txt <- ""
    segs <- data.frame(kind = character(), from = numeric(), to = numeric())
    if (show_light) {
      lw <- light_windows(player, d, wake, bed)
      light_txt <- if (w == "travel") "Daylight before the flight; follow cabin lights on board." else lw$text
      if (w != "travel") {
        segs <- rbind(segs, data.frame(kind = "sleep", from = 0, to = wake))
        if (bed > 12) segs <- rbind(segs, data.frame(kind = "sleep", from = bed, to = 24))
        if (!is.null(lw$avoid)) segs <- rbind(segs, data.frame(kind = "avoid", from = lw$avoid[1], to = lw$avoid[2]))
        segs <- rbind(segs, data.frame(kind = "seek", from = lw$seek[1], to = lw$seek[2]))
      }
      if (away && d == dep_day) segs <- rbind(segs, data.frame(kind = "fly", from = game$depart_time, to = 24))
      if (away && d == arr_day) segs <- data.frame(kind = c("fly", "seek", "sleep"), from = c(0, game$arrive_time, AWAY_BED), to = c(game$arrive_time, game$arrive_time + 1, 24))
      if (!is.na(ses$start)) segs <- rbind(segs, data.frame(kind = "train", from = ses$start, to = ses$start + 1.5))
    }

    gap <- if (show_light) clock_gap(player, d) else 0
    sub <- if (abs(gap) >= 0.75) sprintf("~%d h %s", round(abs(gap)), ifelse(gap > 0, "behind", "ahead")) else day_label(d)
    day_cell <- sprintf('<b>%s</b><br><span class="sub">%s</span>', day_name(date_of(d)), sub)

    rows[[length(rows) + 1]] <- if (show_light) {
      c(day_cell, strip_svg(segs), light_txt, sleep_txt, drink_txt, train_txt, tip)
    } else c(day_cell, train_txt, sleep_txt, drink_txt, tip)
  }
  header <- if (show_light) c("Day", "Your 24 h", "Light", "Sleep", "Drink", "Train / travel", "Tip") else c("Day", "Training", "Sleep", "Drink", "Tip")

  # ---- main goals ----
  fl_main <- fluid_range(plan_days[length(plan_days) %/% 2 + 1]) * kg
  sl_main <- sleep_times(player, plan_days[length(plan_days) %/% 2 + 1])
  goals <- rbind(
    if (show_light) c("Light timing", "Follow the bright-light and sunglasses times") else c("Heat prep", "Afternoon sessions in layers and sauna as planned"),
    c(sprintf("Bed %s &middot; up %s", clock(sl_main[["bed"]]), clock(sl_main[["wake"]])), "Same times every night"),
    c(sprintf("%s-%s L a day", liters(fl_main[1]), liters(fl_main[2])), "Water plus electrolytes around training"))
  if (stage == "gameday") goals[1, ] <- c("Fuel and fluids", sprintf("Pre-game meal ~%s; drink early", clock(game$kickoff - 3.5)))
  if (stage == "recovery") goals[1, ] <- c("Recover and reset", "Evening light, normal bedtime, refuel")

  # ---- how you are doing (last 2 weeks) ----
  recent <- daily %>% filter(name == player, day > report_day - 14, day <= report_day) %>% arrange(day)
  days14 <- (report_day - 13):report_day
  pick <- function(col) sapply(days14, function(dd) { v <- recent[[col]][recent$day == dd]; if (length(v)) v[1] else NA })
  tst14 <- pick("tst") / 60; hoop14 <- pick("hooper"); mx314 <- pick("mx3")
  tst_now <- value_on(player, "tst", report_day); hoop_now <- value_on(player, "hooper", report_day); mx3_now <- value_on(player, "mx3", report_day)
  sol_now <- value_on(player, "sol", report_day)
  tiles <- paste0('<h2>How you are doing (last 2 weeks)</h2><div class="tiles">',
    tile_html("Sleep last night", num(tst_now / 60, 1), "h", sprintf("Normal %s h", num(b$tst_m / 60, 1)),
              if (!is.na(sol_now)) sprintf("Took %d min to fall asleep.", round(sol_now)) else "",
              spark_svg(tst14, b$tst_m / 60, b$tst_s / 60, "#0B2341"), tone_of((tst_now - b$tst_m) / b$tst_s)),
    tile_html("Wellness (Hooper)", num(hoop_now), "/25", sprintf("Normal %s/25", num(b$hoop_m)), "",
              spark_svg(hoop14, b$hoop_m, b$hoop_s, "#1D5FA8"), tone_of((hoop_now - b$hoop_m) / b$hoop_s)),
    tile_html("Hydration (MX3 saliva osmolality)", num(mx3_now), "mOsm", sprintf("Normal %s &middot; target under 66", num(b$mx3_m)),
              if (!is.na(mx3_now) && mx3_now > 65) "Above target this morning." else "In range this morning.",
              spark_svg(mx314, b$mx3_m, b$mx3_s, "#1FB5C1"), ifelse(!is.na(mx3_now) && mx3_now > 100, "red", ifelse(!is.na(mx3_now) && mx3_now > 65, "amber", "green"))),
    "</div>")

  # ---- why this plan (from her own data) ----
  why <- c()
  sleep3 <- mean_na(daily$tst[daily$name == player & daily$day %in% (report_day - 2):report_day])
  if (isTRUE(!is.na(sleep3) && sleep3 < b$tst_m - 30)) {
    why <- c(why, sprintf("<b>Sleep:</b> %s h a night over the last 3 nights vs your normal %s h. Keep the same bed and wake times, keep caffeine to the morning and skip late naps.",
                          num(sleep3 / 60, 1), num(b$tst_m / 60, 1)))
  } else why <- c(why, "<b>Sleep:</b> close to your normal. Keep the same routine.")
  if (isTRUE(!is.na(hoop_now) && hoop_now <= b$hoop_m - 3)) {
    why <- c(why, sprintf("<b>Wellness:</b> %d/25 today vs your normal %s. Tell staff if it stays low.", round(hoop_now), num(b$hoop_m)))
  }
  if (!is.na(mx3_now) && mx3_now > 65) {
    why <- c(why, "<b>Hydration:</b> your MX3 is above target. Spread fluids through the day and use electrolyte drinks around training: sodium helps you hold on to what you drink.")
  }
  if (show_light && stage %in% c("arrival", "gameday", "travel")) {
    gap_now <- clock_gap(player, max(report_day, arr_day))
    why <- c(why, sprintf("<b>Body clock:</b> about %s h behind %s time. Light around the times shown moves it forward; light at the wrong time pulls it back. Kickoff should feel like about %s to your body.",
                          num(max(0, gap_now)), game$city, clock(game$kickoff - clock_gap(player, 0))))
  }
  if (stage == "recovery" && jet_lag_trip) {
    why <- c(why, "<b>Body clock:</b> it is still partly on trip time. Evening light and dim mornings help it settle back over 2-3 days.")
  }
  if (stage %in% c("prep", "week")) {
    hot_hr <- daily %>% filter(name == player, hot_session, day <= report_day, !is.na(warmup_hr)) %>% arrange(day)
    if (nrow(hot_hr) >= 2) why <- c(why, sprintf("<b>Heat prep:</b> warm-up heart rate in the hot sessions went from %d to %d bpm. Lower is a good sign your body is adapting.",
                                                round(hot_hr$warmup_hr[1]), round(hot_hr$warmup_hr[nrow(hot_hr)])))
  }
  cd <- value_on(player, "cycle_day", report_day)
  if (!is.na(cd)) {
    if (p$contraception %in% c("None", "Copper IUD")) {
      if (cd <= 5) why <- c(why, sprintf("<b>Cycle:</b> day %d (period). Stay on top of fluids and iron-rich meals; tell medical staff if symptoms affect training.", cd))
      if (cd >= 15) why <- c(why, sprintf("<b>Cycle:</b> day %d (estimated second half of your cycle). Body temperature runs a little higher now, so you may feel the heat more: keep up fluids, electrolytes and cooling.", cd))
    } else if (grepl("pill", p$contraception)) {
      why <- c(why, sprintf("<b>Cycle:</b> pill day %d. Take your pill at a consistent time; ask medical staff how to time it across time zones.", cd))
    }
  }

  # ---- check-off ----
  checks <- c(if (show_light) "Light timing followed" else "Heat prep / training done",
              "In bed on time", "Hit my fluid target (electrolytes around training)", "Morning MX3 under 66")

  status_text <- switch(st$group,
    "Adapting as expected" = "<b>Adapting as expected.</b> Keep following the plan.",
    "Slower than team"     = "<b>A little slower than the team.</b> Sleep and light timing are your focus.",
    "Medical review"       = "<b>Please check in with medical staff today.</b>",
    "On track"             = "<b>On track.</b> Your numbers are close to your normal.",
    "A little below normal" = "<b>A little below your normal.</b> Focus on sleep and fluids.",
    "Below normal"         = "<b>Below your normal.</b> Please check in with staff.",
    "<b>Not enough data yet.</b>")

  stage_titles <- c(prep = "YOUR PREP PLAN", week = "YOUR FINAL DAYS BEFORE TRAVEL", travel = "YOUR TRAVEL DAY PLAN",
                    arrival = "YOUR PLAN AFTER LANDING", gameday = "YOUR GAME DAY PLAN", recovery = "YOUR RECOVERY PLAN")
  sub <- sprintf("%s &middot; %s - %s", if (away) paste(game$city, game$country, sep = ", ") else "Home game",
                 format(date_of(min(plan_days)), "%a %d %b"), format(date_of(max(plan_days)), "%a %d %b"))

  paste0('<section class="page">',
         header_html(player, sprintf("#%s &middot; %s", p$number, p$position), stage_titles[stage], sub),
         status_html(st, status_text),
         goals_html(goals),
         sprintf("<h2>Your plan, day by day (%s time)</h2>", if (away && stage %in% c("arrival", "gameday")) game$city else "local"),
         table_html(header, rows), if (show_light) strip_key else "",
         tiles,
         "<h2>Why this plan</h2><ul class='why'>", paste0("<li>", why, "</li>", collapse = ""), "</ul>",
         checks_html(checks, plan_days),
         caveat_html("This plan is a starting point and will be adapted by medical, performance and nutrition staff. Ask medical staff before taking melatonin or any sleep aid."),
         "</section>")
}


# =============================================================================
# 11. TEAM REPORT
# =============================================================================

team_page <- function() {
  team <- if (stage %in% c("prep", "week")) players$name else on_trip
  today <- daily %>% filter(name %in% team, day == report_day)
  base  <- baseline %>% filter(name %in% team)

  # ---- key numbers ----
  under6 <- today$name[!is.na(today$tst) & today$tst < 360]
  mx3_hi <- sum(today$mx3 > 65, na.rm = TRUE)
  wu_change <- mean_na(today$warmup_hr - today$wu_m)
  cyc <- today %>% left_join(players %>% select(name, contraception), by = "name")
  natural <- cyc$contraception %in% c("None", "Copper IUD")
  kpi <- function(l, v, n) sprintf('<div class="kpi"><div class="l">%s</div><div class="v">%s</div><div class="n">%s</div></div>', l, v, n)
  trip_started <- jet_lag_trip && report_day >= arr_day
  team_gap <- if (trip_started) median(sapply(team, clock_gap, day = report_day)) else 0
  kpis <- paste0('<h2>Where the team is today</h2><div class="kpis">',
    kpi("Body clock (est.)", if (trip_started) sprintf("~%s h %s", num(abs(team_gap)), ifelse(team_gap >= 0, "behind", "ahead")) else "On home time",
        if (jet_lag_trip) sprintf("Kickoff should feel like ~%s", clock(game$kickoff - median(sapply(team, clock_gap, day = 0)))) else ""),
    kpi("Sleep last night", sprintf("%s h", num(mean_na(today$tst) / 60, 1)), sprintf("Normal %s h &middot; %d under 6 h", num(mean_na(base$tst_m) / 60, 1), length(under6))),
    kpi("Wellness (Hooper)", sprintf("%s/25", num(mean_na(today$hooper), 1)),
        paste0("Normal ", num(mean_na(base$hoop_m), 1), if (any(!is.na(today$jet_lag))) paste0(" &middot; jet lag ", num(mean_na(today$jet_lag), 1), "/10") else "")),
    kpi("MX3 hydration", sprintf("%d of %d", mx3_hi, sum(!is.na(today$mx3))), "above 65 mOsm (mildly dehydrated or more)"),
    kpi("Warm-up heart rate", if (is.na(wu_change)) "No session" else sprintf("%+d bpm", round(wu_change)), "vs home normal"),
    kpi("Menstrual cycle", sprintf("%d affected", sum(today$affected %in% c("Moderate", "Severe"))),
        sprintf("%d on period &middot; %d second half (est.) &middot; %d on hormonal contraception",
                sum(natural & today$cycle_day <= 5, na.rm = TRUE), sum(natural & today$cycle_day >= 15, na.rm = TRUE), sum(!natural))),
    "</div>")

  # ---- status counts ----
  groups <- sapply(team, function(pl) status_of(pl)$group)
  labels <- if (team_compare) c("Adapting as expected", "Slower than team", "Medical review") else c("On track", "A little below normal", "Below normal")
  counts <- c(sum(groups == labels[1]), sum(groups == labels[2]), sum(!groups %in% c(labels[1:2], "No data")))
  counts_html <- sprintf('<h2>Status%s</h2><div class="counts"><div class="c-green"><b>%d</b>%s</div><div class="c-amber"><b>%d</b>%s</div><div class="c-red"><b>%d</b>%s</div></div>',
                         if (team_compare) " compared with the team's expected travel dip" else " compared with each player's normal",
                         counts[1], labels[1], counts[2], paste0(labels[2], ": check in"), counts[3], labels[3])

  # ---- needs attention (named, with reasons) ----
  att <- c()
  for (pl in team) {
    x <- today[today$name == pl, ]; bb <- base[base$name == pl, ]
    if (nrow(x) == 0 || nrow(bb) == 0) next
    pos <- players$position[players$name == pl]
    why <- c()
    if (!is.na(x$tst) && x$tst < 390) why <- c(why, sprintf("%s h sleep (normal %s)", num(x$tst / 60, 1), num(bb$tst_m / 60, 1)))
    if (!is.na(x$sol) && x$sol > 45) why <- c(why, sprintf("%d min to fall asleep", round(x$sol)))
    if (isTRUE(!is.na(x$hooper) && x$hooper <= bb$hoop_m - 4)) why <- c(why, sprintf("Hooper %d/25 (normal %s)", round(x$hooper), num(bb$hoop_m)))
    if (isTRUE(!is.na(x$mx3) && x$mx3 > 65 && x$mx3 > bb$mx3_m + 20)) why <- c(why, sprintf("MX3 %d (normal %s)", round(x$mx3), num(bb$mx3_m)))
    if (!is.na(x$jet_lag) && x$jet_lag >= 6) why <- c(why, sprintf("jet lag %d/10", round(x$jet_lag)))
    if (isTRUE(!is.na(x$warmup_hr) && x$warmup_hr - bb$wu_m >= 12)) why <- c(why, sprintf("warm-up HR +%d bpm", round(x$warmup_hr - bb$wu_m)))
    if (x$affected %in% c("Moderate", "Severe")) why <- c(why, sprintf("cycle symptoms affecting training (%s)", tolower(x$affected)))
    st <- status_of(pl)
    if (st$group == "Medical review" || (st$tone != "green" && length(why) >= 2) || length(why) >= 3) {
      lead <- if (st$group == "Medical review") ": medical review." else "."
      att <- c(att, sprintf("<li><b>%s (%s)%s</b> %s.</li>", pl, pos, lead, paste(why, collapse = ", ")))
    }
  }
  if (length(under6) > 0) {
    s6 <- today %>% filter(name %in% under6) %>% arrange(tst)
    att <- c(att, sprintf("<li><b>Under 6 h sleep last night:</b> %s.</li>", paste(sprintf("%s %s", s6$name, num(s6$tst / 60, 1)), collapse = ", ")))
  }
  if (length(att) == 0) att <- "<li>No one stands out today.</li>"

  # ---- team trends (last 2 weeks) ----
  days14 <- (report_day - 13):report_day
  trend <- daily %>% filter(name %in% team, day %in% days14) %>% group_by(day) %>%
    summarise(tst = mean_na(tst) / 60, hooper = mean_na(hooper), mx3 = mean_na(mx3), wu = mean_na(warmup_hr), .groups = "drop")
  tv <- function(col) sapply(days14, function(dd) { v <- trend[[col]][trend$day == dd]; if (length(v)) v else NA })
  last_val <- function(v) if (all(is.na(v))) NA else v[max(which(!is.na(v)))]
  trends <- paste0('<h2>Team trends (last 2 weeks)</h2><div class="tiles two">',
    tile_html("Sleep", num(last_val(tv("tst")), 1), "h", sprintf("Normal %s h", num(mean_na(base$tst_m) / 60, 1)), "", spark_svg(tv("tst"), mean_na(base$tst_m) / 60, 0.25, "#0B2341"), "grey"),
    tile_html("Hooper", num(last_val(tv("hooper")), 1), "/25", sprintf("Normal %s", num(mean_na(base$hoop_m), 1)), "", spark_svg(tv("hooper"), mean_na(base$hoop_m), 0.5, "#1D5FA8"), "grey"),
    tile_html("MX3", num(last_val(tv("mx3"))), "mOsm", sprintf("Normal %s", num(mean_na(base$mx3_m))), "", spark_svg(tv("mx3"), mean_na(base$mx3_m), 4, "#1FB5C1"), "grey"),
    tile_html("Warm-up HR", num(last_val(tv("wu"))), "bpm", sprintf("Normal %s", num(mean_na(base$wu_m))), "", spark_svg(tv("wu"), mean_na(base$wu_m), 2, "#F7923A"), "grey"),
    "</div>")

  # ---- team plan for the days ahead ----
  team_wake <- median(players$wake); team_bed <- median(players$bed)
  plan_rows <- lapply(plan_days, function(d) {
    w <- where_on(d); ses <- session_on(d)
    wake <- if (w == "away") AWAY_WAKE else team_wake
    bed  <- if (w == "away") AWAY_BED else team_bed
    if (d == 0) bed <- game$kickoff + 4.5
    light <- ""
    if (jet_lag_trip && w == "away") {
      gap <- median(sapply(team, clock_gap, day = d))
      low <- (team_wake - 2.5 + gap) %% 24
      light <- if (gap >= 0.75 && low > wake) sprintf("; sunglasses until %s, bright light %s-%s", clock(low), clock(low), clock(low + 4)) else "; daylight in the morning"
    }
    meals <- if (d == 0) sprintf("Breakfast %s &middot; lunch 12:30 PM &middot; pre-game meal %s", clock(wake + 0.5), clock(game$kickoff - 3.5))
             else if (!is.na(ses$start) && ses$start >= 15) sprintf("Breakfast %s &middot; lunch 12:30 PM &middot; snack %s &middot; dinner 8:00 PM", clock(wake + 0.5), clock(ses$start - 2.5))
             else sprintf("Breakfast %s &middot; lunch 12:30 PM &middot; dinner 7:00 PM", clock(wake + 0.5))
    train <- if (d == 0) sprintf("Kickoff %s", clock(game$kickoff)) else ses$text
    if (away && d == dep_day) { train <- sprintf("Depart %s", clock(game$depart_time)); meals <- "Eat on destination meal times once on board" }
    if (away && d == arr_day) train <- sprintf("Land %s; walk and stretch", clock(game$arrive_time))
    if (jet_lag_trip && w == "away" && !is.na(ses$start)) {
      body <- ses$start - median(sapply(team, clock_gap, day = d))
      train <- paste0(train, sprintf(" (feels like %s)", clock(body)))
    }
    c(sprintf("<b>%s</b>", day_name(date_of(d))), paste0("Up ", clock(wake), light), meals, train, paste("Lights out", clock(bed)))
  })
  fl <- fluid_range(plan_days[1])
  plan_html <- paste0(sprintf("<h2>Team plan, %s to %s</h2>", day_name(date_of(min(plan_days))), day_name(date_of(max(plan_days)))),
    table_html(c("Day", "Wake and light", "Meals", "Training", "Bed"), plan_rows),
    sprintf('<div class="fluids"><b>Fluids:</b> about %d-%d ml/kg a day (team average about %s L); 5-7 ml/kg 2-4 h before training; electrolyte drinks around sessions in the heat; weigh before and after and replace 1.25-1.5 L per kg lost. <b>Naps</b> 30 min max, before 3:00 PM. <b>Caffeine</b> before noon on travel and arrival days.</div>',
            fl[1], fl[2], liters(mean(fl) * mean(players$weight_kg))))

  # ---- what on track looks like ----
  track <- switch(stage,
    prep = c("<b>Heat prep:</b> warm-up HR in the afternoon sessions dropping session to session.",
             "<b>Sleep:</b> within 30 min of each player's normal.", "<b>Wellness:</b> Hooper within 2 points of normal.",
             "<b>Hydration:</b> MX3 under 66 most mornings.", "<b>Attendance:</b> every heat session and sauna done.",
             "<b>Escalate if:</b> Hooper 12 or lower, MX3 over 100, illness signs."),
    week = c("<b>Sleep shift:</b> bedtimes 45 min earlier each night before an eastbound flight.",
             "<b>Sleep:</b> 7 h or more on the shift nights.", "<b>Hydration:</b> MX3 under 66 on the morning of travel.",
             "<b>Wellness:</b> Hooper within 2 points of normal.", "<b>Heat prep:</b> last sessions done.",
             "<b>Escalate if:</b> illness signs before travel or Hooper 12 or lower."),
    travel = c("<b>On the plane:</b> sleep during destination night; eat on destination meal times.",
               "<b>Fluids:</b> about 250 ml an hour awake; little or no caffeine.", "<b>Movement:</b> walk every 1-2 h.",
               "<b>On landing:</b> daylight until sunset, no naps, local bedtime.", "<b>Next morning:</b> MX3 under 100.",
               "<b>Escalate if:</b> illness signs or no sleep on the flight."),
    arrival = c("<b>Sleep:</b> back to 7 h or more, falling asleep in under 30 min, by 2 days before the game.",
                "<b>Wellness:</b> Hooper within 2 points of home normal.", "<b>Warm-up HR:</b> falling a few bpm each session; within about 5 bpm of normal the day before.",
                "<b>Hydration:</b> MX3 under 66 most mornings.", "<b>Jet lag:</b> 2/10 or lower the day before.",
                "<b>Escalate if:</b> under 6 h sleep two nights running, Hooper 12 or lower, MX3 over 100, warm-up HR not falling."),
    gameday = c("<b>Fuel:</b> pre-game meal 3-4 h before kickoff.", "<b>Fluids:</b> 5-7 ml/kg 2-4 h before kickoff; electrolytes in the heat.",
                "<b>Cooling:</b> ice towels and cold drinks before and at half time.", "<b>After:</b> recovery meal and 1.25-1.5 L per kg lost.",
                "<b>Sleep:</b> in bed within about 1.5 h of getting back.", "<b>Escalate if:</b> heat illness signs, injury or illness."),
    recovery = c("<b>Sleep:</b> back to normal within 2-3 nights.", "<b>Wellness:</b> Hooper back within 2 points of normal.",
                 "<b>Jet lag:</b> 2/10 or lower by day 3 at home.", "<b>Jump:</b> CMJ back within 5% of normal.",
                 "<b>Hydration:</b> MX3 under 66.", "<b>Escalate if:</b> sleep still short after 3 nights or illness signs."))
  track_html <- paste0("<h2>What on track looks like</h2><div class='track'>",
                       paste0(sprintf("<div%s>%s</div>", ifelse(grepl("Escalate", track), " class='flag'", ""), track), collapse = ""), "</div>")

  stage_titles <- c(prep = "PREP", week = "ONE WEEK OUT", travel = "TRAVEL DAY", arrival = "ARRIVAL", gameday = "GAME DAY", recovery = "RECOVERY")
  meta <- sprintf("%s &middot; Game %s, %s%s &middot; %d players", if (away) paste(game$city, game$country, sep = ", ") else "Home game",
                  format(game_date, "%a %d %b"), clock(game$kickoff),
                  if (away && zones > 0) sprintf(" (%s home)", clock(game$kickoff - game$time_diff)) else "", length(team))

  paste0('<section class="page">',
         header_html(sprintf("Team %s Report", tools::toTitleCase(tolower(stage_titles[stage]))), meta, stage_titles[stage], paste("Data through", day_name(report_date))),
         kpis, counts_html,
         '<div class="cols"><div><h2>Needs attention</h2><ul class="att">', paste(att, collapse = ""), "</ul></div><div>", trends, "</div></div>",
         plan_html, track_html,
         caveat_html("Recommendations are general and evidence-based; medical, performance and nutrition staff will adapt them for individual players."),
         "</section>")
}


# =============================================================================
# 12. WRITE HTML AND PDF
# =============================================================================

template <- paste(readLines(TEMPLATE_FILE, warn = FALSE, encoding = "UTF-8"), collapse = "\n")

# Put the title and the page into the template (plain text swap, no regex)
fill <- function(text, key, value) {
  parts <- strsplit(text, key, fixed = TRUE)[[1]]
  paste0(parts[1], value, paste(parts[-1], collapse = value))
}

write_report <- function(title, page_html, file_name) {
  html <- fill(template, "{{TITLE}}", title)
  html <- fill(html, "{{PAGES}}", page_html)
  path <- file.path(OUT_DIR, file_name)
  writeLines(html, path, useBytes = TRUE)
  cat("Created:", path, "\n")
  path
}

# Use Edge or Chrome, whichever is installed
find_browser <- function() {
  paths <- c("C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe",
             "C:/Program Files/Microsoft/Edge/Application/msedge.exe",
             "C:/Program Files/Google/Chrome/Application/chrome.exe",
             file.path(Sys.getenv("LOCALAPPDATA"), "Google/Chrome/Application/chrome.exe"))
  found <- paths[file.exists(paths)]
  if (length(found) > 0) Sys.setenv(CHROMOTE_CHROME = found[1])
}

make_pdf <- function(html_path) {
  s <- chromote::ChromoteSession$new()
  on.exit(s$close())
  s$Page$navigate(paste0("file:///", normalizePath(html_path, winslash = "/")))
  Sys.sleep(1.5)
  pdf <- s$Page$printToPDF(printBackground = TRUE, preferCSSPageSize = TRUE)
  writeBin(jsonlite::base64_dec(pdf$data), sub("\\.html$", ".pdf", html_path))
}


# =============================================================================
# 13. RUN
# =============================================================================

cat("\nREPORTS\n")
athletes <- if (stage %in% c("prep", "week")) players$name else on_trip
for (i in seq_along(athletes)) cat(sprintf("%d = %s\n", i, athletes[i]))
cat(sprintf("%d = Team report\n%d = All players + team report\n", length(athletes) + 1, length(athletes) + 2))
pick <- ask("Pick a report: ", length(athletes) + 2)

tag <- paste(game$game_id, STAGES[stage])
files <- c()
if (pick <= length(athletes)) {
  files <- write_report(paste(athletes[pick], "|", tag), athlete_page(athletes[pick]),
                        paste0(gsub(" ", "_", athletes[pick]), "_", game$game_id, "_", stage, ".html"))
} else {
  if (pick == length(athletes) + 2) {
    for (a in athletes) files <- c(files, write_report(paste(a, "|", tag), athlete_page(a), paste0(gsub(" ", "_", a), "_", game$game_id, "_", stage, ".html")))
  }
  files <- c(files, write_report(paste("Team |", tag), team_page(), paste0("Team_", game$game_id, "_", stage, ".html")))
}

if (MAKE_PDF) {
  if (requireNamespace("chromote", quietly = TRUE)) {
    find_browser()
    for (f in files) make_pdf(f)
    cat("PDFs saved next to the HTML files.\n")
  } else cat("No PDFs: run install.packages(\"chromote\") once to turn them on.\n")
}
cat("Done. Reports are in", OUT_DIR, "\n")
