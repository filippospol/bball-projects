# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
#
# Team stats from all three sources, one CSV each, everything in TOTALS:
#   NBA.com | PBP Stats | Basketball Reference
# Plus a FORM & CONTEXT pull (standings, recent-form efficiency, East vs West).
# Author: Filippos Polyzos
#
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# ++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++

pacman::p_load(tidyverse, jsonlite, hoopR)

season = "2026-27"

# ---- Shared helpers -------------------------------------------------------------------------
pull1 = possibly(function(fn, ...) fn(...) %>% pluck(1), otherwise = NULL)

# Prefix non-key cols with a tag, drop the named dup cols, key column to character.
prefix_cols = function(df, tag, key, drop = character()) {
  if (is.null(df) || !key %in% names(df)) return(NULL)
  as_tibble(df) %>%
    mutate(across(all_of(key), as.character)) %>%
    select(-any_of(drop)) %>%
    rename_with(~ paste0(tag, "_", .x), .cols = -any_of(key))
}
tag_nba = function(df, tag) prefix_cols(df, tag, "TEAM_ID",
                                        drop = c("TEAM_NAME", "TEAM_ABBREVIATION", "TEAM_CITY", "CFID", "CFPARAMS"))
tag_bb  = function(df, tag) prefix_cols(df, tag, "TEAM", drop = c("SEASON", "TEAM_NAME"))

# =============================================================================================
# SOURCE 1 - nba.com (hoopR)  ->  one wide master
# =============================================================================================

# leaguedashteamstats, every measure type
team_measures = c(
  Base        = "Base",         Advanced = "Advanced", Misc     = "Misc",
  FourFactors = "Four Factors", Scoring  = "Scoring",  Opponent = "Opponent",
  Usage       = "Usage",        Defense  = "Defense"
)
team_raw = imap(team_measures, function(mt, tag) {
  Sys.sleep(0.6)
  pull1(nba_leaguedashteamstats, season = season, per_mode = "Totals", measure_type = mt)
})
if (is.null(team_raw$Base)) stop("Base team stats failed to load - cannot continue.")
nba_names = team_raw$Base %>% transmute(TEAM_ID = as.character(TEAM_ID), TEAM_NAME)
team_list = imap(team_raw, ~ tag_nba(.x, paste0("T_", .y)))

# clutch (advanced): overall / ahead / behind
clutch_specs = tribble(
  ~tag,            ~ahead_behind,
  "CLUTCH",        "Ahead or Behind",
  "CLUTCH_AHEAD",  "Ahead or Tied",
  "CLUTCH_BEHIND", "Behind or Tied"
)
clutch_list = pmap(clutch_specs, function(tag, ahead_behind) {
  Sys.sleep(0.6)
  pull1(nba_leaguedashteamclutch, season = season, per_mode = "Totals",
        measure_type = "Advanced", ahead_behind = ahead_behind) %>% tag_nba(tag)
})

# hustle (incl. box outs)
hustle_w = pull1(nba_leaguehustlestatsteam, season = season, per_mode = "Totals") %>% tag_nba("HUSTLE")

# synergy play types (off + def) -> wide; retry in PerGame if Totals is empty
play_types = c("Isolation", "Transition", "PRBallHandler", "PRRollman", "Postup",
               "Spotup", "Handoff", "Cut", "OffScreen", "OffRebound", "Misc")
get_synergy = function(mode) {
  crossing(type_grouping = c("offensive", "defensive"), play_type = play_types) %>%
    pmap_dfr(function(type_grouping, play_type) {
      Sys.sleep(0.6)
      pull1(nba_synergyplaytypes, season = season, per_mode = mode, player_or_team = "T",
            season_type_all_star = "Regular Season",
            type_grouping = type_grouping, play_type = play_type)
    })
}
synergy = get_synergy("Totals")
if (!nrow(synergy)) { message("synergy empty in Totals - retrying in PerGame"); synergy = get_synergy("PerGame") }
if (nrow(synergy) && "TEAM_ID" %in% names(synergy)) {
  syn_vals = intersect(c("POSS", "POSS_PCT", "PPP", "PTS", "FGM", "FGA", "FG_PCT", "EFG_PCT", "PERCENTILE"),
                       names(synergy))
  synergy_wide = synergy %>%
    mutate(TEAM_ID = as.character(TEAM_ID)) %>%
    select(TEAM_ID, TYPE_GROUPING, PLAY_TYPE, all_of(syn_vals)) %>%
    pivot_wider(names_from = c(TYPE_GROUPING, PLAY_TYPE), values_from = all_of(syn_vals),
                names_glue = "SYN_{TYPE_GROUPING}_{PLAY_TYPE}_{.value}")
} else { message("synergy came back empty - skipping it"); synergy_wide = NULL }

# shot dashboard (team + opponent, every bucket) -> wide
dash = tribble(
  ~category,          ~arg,                   ~value,
  "General",          "general_range",        "Catch and Shoot",
  "General",          "general_range",        "Pullups",
  "General",          "general_range",        "Less Than 10 ft",
  "ShotClock",        "shot_clock_range",     "24-22",
  "ShotClock",        "shot_clock_range",     "22-18 Very Early",
  "ShotClock",        "shot_clock_range",     "18-15 Early",
  "ShotClock",        "shot_clock_range",     "15-7 Average",
  "ShotClock",        "shot_clock_range",     "7-4 Late",
  "ShotClock",        "shot_clock_range",     "4-0 Very Late",
  "Dribbles",         "dribble_range",        "0 Dribbles",
  "Dribbles",         "dribble_range",        "1 Dribble",
  "Dribbles",         "dribble_range",        "2 Dribbles",
  "Dribbles",         "dribble_range",        "3-6 Dribbles",
  "Dribbles",         "dribble_range",        "7+ Dribbles",
  "TouchTime",        "touch_time_range",     "Touch < 2 Seconds",
  "TouchTime",        "touch_time_range",     "Touch 2-6 Seconds",
  "TouchTime",        "touch_time_range",     "Touch 6+ Seconds",
  "ClosestDefender",  "close_def_dist_range", "0-2 Feet - Very Tight",
  "ClosestDefender",  "close_def_dist_range", "2-4 Feet - Tight",
  "ClosestDefender",  "close_def_dist_range", "4-6 Feet - Open",
  "ClosestDefender",  "close_def_dist_range", "6+ Feet - Wide Open"
)
pull_dash = function(side, arg, value) {
  # do.call with the function NAME, not the object: these fns read match.call()
  # internally, and a closure there errors out (-> silent NULL).
  fname = if (side == "team") "nba_leaguedashteamptshot" else "nba_leaguedashoppptshot"
  args  = list(season = season, per_mode = "Totals")
  args[[arg]] = value
  tryCatch(do.call(fname, args) %>% pluck(1),
           error = function(e) { message("shot_dash ", side, "/", value, ": ", conditionMessage(e)); NULL })
}
shot_dash = crossing(side = c("team", "opponent"), dash) %>%
  pmap_dfr(function(side, category, arg, value) {
    Sys.sleep(0.6)
    d = pull_dash(side, arg, value)
    if (is.null(d)) return(NULL)
    d %>% mutate(SIDE = side, CATEGORY = category, RANGE = value)
  })
if (nrow(shot_dash) && "TEAM_ID" %in% names(shot_dash)) {
  dash_vals = intersect(c("FGA_FREQUENCY", "FGM", "FGA", "FG_PCT", "EFG_PCT",
                          "FG2A_FREQUENCY", "FG2M", "FG2A", "FG2_PCT",
                          "FG3A_FREQUENCY", "FG3M", "FG3A", "FG3_PCT"), names(shot_dash))
  shot_dash_wide = shot_dash %>%
    mutate(TEAM_ID = as.character(TEAM_ID),
           KEY = gsub("[^A-Za-z0-9]+", "_", paste(SIDE, CATEGORY, RANGE))) %>%
    select(TEAM_ID, KEY, all_of(dash_vals)) %>%
    pivot_wider(names_from = KEY, values_from = all_of(dash_vals), names_glue = "SHOTDASH_{KEY}_{.value}")
} else { message("shot dashboard came back empty - skipping it"); shot_dash_wide = NULL }

# shot locations (team + opponent x By Zone / 5ft / 8ft)
sides  = c(team = "Base", opponent = "Opponent")
ranges = c("By Zone", "5ft Range", "8ft Range")
shotloc_list = crossing(side = names(sides), distance_range = ranges) %>%
  pmap(function(side, distance_range) {
    Sys.sleep(0.6)
    d   = pull1(nba_leaguedashteamshotlocations, season = season, per_mode = "Totals",
                measure_type = sides[[side]], distance_range = distance_range)
    tag_nba(d, paste0("SHOTLOC_", toupper(side), "_", gsub("[^A-Za-z0-9]+", "", distance_range)))
  })

# tracking - every measure type
measure_types = c("Drives", "Defense", "CatchShoot", "Passing", "Possessions", "PullUpShot",
                  "Rebounding", "Efficiency", "SpeedDistance", "ElbowTouch", "PostTouch", "PaintTouch")
tracking_list = set_names(measure_types) %>%
  imap(function(mt, nm) {
    Sys.sleep(0.6)
    pull1(nba_leaguedashptstats, season = season, per_mode = "Totals",
          player_or_team = "Team", pt_measure_type = mt) %>% tag_nba(paste0("TRK_", nm))
  })

# join + write
nba_team_master = c(list(nba_names), team_list, list(hustle_w), clutch_list,
                    list(synergy_wide, shot_dash_wide), shotloc_list, tracking_list) %>%
  compact() %>%
  reduce(left_join, by = "TEAM_ID") %>%
  mutate(across(-any_of(c("TEAM_ID", "TEAM_NAME")), ~ suppressWarnings(as.numeric(.x)))) %>%
  relocate(TEAM_ID, TEAM_NAME)

# =============================================================================================
# SOURCE 2 - pbpstats  ->  team + opponent totals merged
# =============================================================================================
pbp_base = "https://raw.githubusercontent.com/filippospol/bball-projects/refs/heads/main/pbpstats"
source(file.path(pbp_base, "pbp_totals.R"))
# source("pbpstats/pbp_totals.R")   # if cloned locally

pbp_team_raw = pbp_totals(season, type = "Team",     stat_type = "Totals", clean_names = "snake")
pbp_opp_raw  = pbp_totals(season, type = "Opponent", stat_type = "Totals", clean_names = "snake")

pbp_team = pbp_team_raw %>%
  left_join(pbp_opp_raw, by = c("season", "team", "team_id"), suffix = c("_tm", "_opp"))

# =============================================================================================
# SOURCE 3 - basketball-reference  ->  team + opponent modes + standings merged
# =============================================================================================
bb_base = "https://raw.githubusercontent.com/filippospol/bball-projects/refs/heads/main/bbref"
source(file.path(bb_base, "bbref_team_stats.R"))
source(file.path(bb_base, "bbref_standings.R"))
# source("bbref/bbref_team_stats.R"); source("bbref/bbref_standings.R")   # if cloned locally

bb_team_modes = c("totals", "advanced", "shooting")   # advanced is team-only on bbref
bb_opp_modes  = c("totals", "shooting")
bb_team_raw = set_names(bb_team_modes) %>% map(~ bbref_team_stats(season, mode = .x, side = "team"))
bb_opp_raw  = set_names(bb_opp_modes)  %>% map(~ bbref_team_stats(season, mode = .x, side = "opponent"))

bb_names = bb_team_raw$totals %>% transmute(TEAM = as.character(TEAM), TEAM_NAME)
bbref_team = c(
  list(bb_names),
  imap(bb_team_raw, ~ tag_bb(.x, paste0("TEAM_", toupper(.y)))),
  imap(bb_opp_raw,  ~ tag_bb(.x, paste0("OPP_",  toupper(.y)))),
  list(tag_bb(bbref_standings(season), "STAND"))
) %>% compact() %>%
  reduce(left_join, by = "TEAM") %>%
  relocate(TEAM, TEAM_NAME)

# =============================================================================================
# SOURCE 4 - form & context (nba.com)  ->  standings + recent form + East vs West
# Kept as its own CSV, not folded into the master: records/streaks are text ("7-3", "W 3")
# and the master is coerced all-numeric. Keyed on TEAM_ID, so it joins onto the master.
# =============================================================================================

# standings: record, conference rank, L10, current streak, home/road
st = pull1(nba_leaguestandingsv3, season = season, season_type = "Regular Season")
if (is.null(st)) stop("standings failed to load - cannot continue.")
standings = st %>%
  transmute(
    TEAM_ID     = as.character(TeamID),
    TEAM_NAME   = paste(TeamCity, TeamName),
    CONFERENCE  = Conference,
    DIVISION    = Division,
    W           = as.numeric(WINS),
    L           = as.numeric(LOSSES),
    WIN_PCT     = as.numeric(WinPCT),
    CONF_RANK   = as.numeric(PlayoffRank),     # rank within own conference
    CONF_RECORD = ConferenceRecord,
    DIV_RECORD  = DivisionRecord,
    CONF_GB     = ConferenceGamesBack,         # kept as text ("-" for the leader)
    HOME        = HOME,
    ROAD        = ROAD,
    LAST10      = L10,                          # last-10 record, e.g. "7-3"
    CURR_STREAK = as.numeric(CurrentStreak),    # signed: + wins, - losses
    STREAK      = strCurrentStreak              # e.g. "W 3" / "L 2"
  )

# East vs West head-to-head record (legacy standings, where available)
ew = pull1(nba_leaguestandings, season = season, season_type = "Regular Season")
if (!is.null(ew) && all(c("vsEast", "vsWest") %in% names(ew))) {
  ew_sel = ew %>% transmute(TEAM_ID = as.character(TeamID), VS_EAST = vsEast, VS_WEST = vsWest)
} else {
  message("vsEast/vsWest not in this hoopR version - skipping inter-conference record")
  ew_sel = NULL
}

# recent-form efficiency windows (Advanced ratings are rates; GP/W/L cover the window)
adv_window = function(label, ...) {
  d = pull1(nba_leaguedashteamstats, season = season, per_mode = "Totals",
            measure_type = "Advanced", ...)
  if (is.null(d)) { message("efficiency window '", label, "' came back empty"); return(NULL) }
  d %>% transmute(
    TEAM_ID              = as.character(TEAM_ID),
    "{label}_GP"      := as.numeric(GP),
    "{label}_W"       := as.numeric(W),
    "{label}_L"       := as.numeric(L),
    "{label}_OFF_RTG" := as.numeric(OFF_RATING),
    "{label}_DEF_RTG" := as.numeric(DEF_RATING),
    "{label}_NET_RTG" := as.numeric(NET_RATING),
    "{label}_PACE"    := as.numeric(PACE)
  )
}
date_to   = format(Sys.Date(),      "%m/%d/%Y")
date_from = format(Sys.Date() - 14, "%m/%d/%Y")   # last 2 weeks
l2w  = adv_window("L2W",  date_from = date_from, date_to = date_to)   # last 2 weeks
l10g = adv_window("L10G", last_n_games = 10)                          # last 10 games

team_form = c(list(standings, ew_sel, l2w, l10g)) %>%
  compact() %>%
  reduce(left_join, by = "TEAM_ID") %>%
  arrange(CONFERENCE, CONF_RANK)

# East vs West summary (conference-level efficiency + record)
adv_full = pull1(nba_leaguedashteamstats, season = season, per_mode = "Totals", measure_type = "Advanced")
conf_summary = adv_full %>%
  transmute(TEAM_ID = as.character(TEAM_ID),
            OFF = as.numeric(OFF_RATING), DEF = as.numeric(DEF_RATING),
            NET = as.numeric(NET_RATING), PACE = as.numeric(PACE)) %>%
  left_join(standings %>% select(TEAM_ID, CONFERENCE, W, L), by = "TEAM_ID") %>%
  group_by(CONFERENCE) %>%
  summarise(
    TEAMS       = n(),
    W           = sum(W), L = sum(L),
    WIN_PCT     = sum(W) / (sum(W) + sum(L)),
    AVG_OFF_RTG = mean(OFF),
    AVG_DEF_RTG = mean(DEF),
    AVG_NET_RTG = mean(NET),
    AVG_PACE    = mean(PACE),
    .groups = "drop"
  )

cat("done:\n",
    " nba     ", nrow(nba_team_master), "x", ncol(nba_team_master), "\n",
    " pbp     ", nrow(pbp_team),        "x", ncol(pbp_team),        "\n",
    " bbref   ", nrow(bbref_team),      "x", ncol(bbref_team),      "\n",
    " form    ", nrow(team_form),       "x", ncol(team_form),       "\n",
    " conf    ", nrow(conf_summary),    "x", ncol(conf_summary),    "\n")

# Write files (csv of json):
write.csv(nba_team_master, paste0("nba_team_master_", season, "_totals.csv"), row.names = FALSE)
write.csv(pbp_team, paste0("pbp_team_", season, "_totals.csv"), row.names = FALSE)
write.csv(bbref_team, paste0("bbref_team_", season, ".csv"), row.names = FALSE)
write.csv(team_form, paste0("nba_team_form_", season, ".csv"), row.names = FALSE)
write.csv(conf_summary, paste0("nba_conference_summary_", season, ".csv"), row.names = FALSE)
jsonlite::write_json(list(master = nba_team_master, pbp = pbp_team, bbref = bbref_team, form = team_form, conference = conf_summary), paste0("nba_teams_", season, ".json"), dataframe = "rows", na = "null", auto_unbox = TRUE)