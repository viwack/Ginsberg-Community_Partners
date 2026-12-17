library(shiny)
library(bslib)
library(leaflet)
library(dplyr)
library(tidyr)
library(htmltools)
library(DT)

# ── Flexible date parsing ───────────────────────────────────────────────────
# data_processing.R used to read dates as plain CSV text ("09/01/2024"),
# which passed straight through unchanged. It now reads the source
# workbook with read_xlsx(), which returns a real Date object - and
# write.csv() serializes a Date column as ISO text ("2024-09-01") by
# default, not mm/dd/yyyy. Every date field downstream of that switch
# silently changed format, which is exactly what was breaking FY (and
# therefore the "recent match" filter) and Partner Since: both were
# parsing a date that no longer matched the format string they assumed.
# Handling both formats here, rather than hardcoding one, means a future
# re-export - in either direction - won't quietly break this again.
parse_flexible_date <- function(x) {
  x <- trimws(as.character(x))
  is_iso <- grepl("^\\d{4}-\\d{2}-\\d{2}$", x)
  out <- as.Date(rep(NA_character_, length(x)))
  if (any(is_iso, na.rm = TRUE)) {
    out[is_iso] <- as.Date(x[is_iso], format = "%Y-%m-%d")
  }
  slashed <- !is_iso & grepl("/", x)
  if (any(slashed, na.rm = TRUE)) {
    year_part <- sub(".*/", "", x[slashed])
    fmt       <- ifelse(nchar(year_part) == 4, "%m/%d/%Y", "%m/%d/%y")
    out[slashed] <- as.Date(x[slashed], format = fmt)
  }
  out
}

# ── Data loading ──────────────────────────────────────────────────────────────
orgs     <- read.csv("Accounts_wideCategories_Geocoded.csv", stringsAsFactors = FALSE)
websites <- read.csv("websites.csv", stringsAsFactors = FALSE)
orgs     <- orgs |> left_join(websites, by = "Account.Name")

# ── Manual geocode corrections ─────────────────────────────────────────────
fix_org <- function(data, name, addr1, city, state, zip, lat, lon) {
  idx <- which(data$Account.Name == name)
  if (length(idx) == 0) return(data)
  data$Billing.Address.Line.1[idx]  <- addr1
  data$Billing.City[idx]            <- city
  data$Billing.State.Province[idx]  <- state
  data$Billing.Zip.Postal.Code[idx] <- zip
  data$latitude[idx]                <- lat
  data$longitude[idx]               <- lon
  data
}

# These two rows had missing/malformed source addresses that the geocoder arcgis failed on.
orgs <- orgs |>
  fix_org("Detroit People's Platform",
          addr1 = "7700 Second Ave. #509", city = "Detroit", state = "MI", zip = "48202",
          lat = 42.3760, lon = -83.0780) |>
  fix_org("Next Chapter Bookclub of Saline",
          addr1 = "6711 Robison Ln", city = "Saline", state = "MI", zip = "48176",
          lat = 42.1934, lon = -83.7075)

# Remaining accounts that still have no usable address on file.
no_geo_names <- c(
  "Acts of Change Network- Peacenic", "Association of Businesses of Color (Ypsilanti)",
  "Resource Generation", "Justice InDeed", "Ballmer Group",
  "Coalition for Re-envisioning Our Safety", "Community Participatory Defense Team - Washtenaw",
  "The Equitable Ann Arbor Land Trust", "Buenos Vecinos", 
  "Our Village", "National Wild Turkey Federation - Michigan State Chapter",
  "Breyko", "Reproductive Freedom for All - Michigan", "Depot Town Events",
  "Concert Music Outreach Collective", "Superhero Training Academy",
  "Voce Velata", "Laotian American Community of Michigan",
  "FutureRoot", "Huron Valley Worker Organizing and Research Center",
  "Detroit VITALS (Virtual Intersystem Telemedicine and Lifestyles Services)",
  "Elite Level Athlete", "Healthy Dearborn (Beaumont Health)", 
  "Liberate Don't Incarcerate", "Neighbors for More Neighbors, Ann Arbor",
  "Next Chapter Bookclub of Saline", "Office of Migrant Affairs",
  "Peace Players: Detroit", "Power of Predestiny Ministries",
  "Rescue Mi Nature Now", "Washtenaw Association of Volunteer Coordinators",
  "What's Left Ypsilanti", "YpsiNICE", "Ypsi Can I Share", "Empact",
  "Kingdom Builders", "Lesbian Media Club", "L\u00edderes de la Comunidad"
)
# Any account that still has no coordinates (e.g. a failed geocode) is treated
# as having no usable geographic data, so it appears on the "No Geographic
# Data" tab instead of silently disappearing from both the map and that tab.
# Next Chapter Bookclub of Saline was manually corrected above and now has
# coordinates, so it comes off the list and goes back on the map.
no_geo_names <- union(
  setdiff(no_geo_names, "Next Chapter Bookclub of Saline"),
  orgs$Account.Name[is.na(orgs$latitude) | is.na(orgs$longitude)]
)

# ── Upcoming fields (not in the data yet) ──────────────────────────────────
# A field  coming later: a whole-number "total matches" count per org.
if (!"Total.Matches" %in% names(orgs)) {
  orgs$Total.Matches <- NA_integer_
}
if (!"Created.Date" %in% names(orgs)) {
  orgs$Created.Date <- as.Date(NA)
} else {
  orgs$Created.Date <- parse_flexible_date(orgs$Created.Date)
}
# Mission Statement backs up Description in the "About" section on an org's page when there's no description on file.
if (!"Mission.Statement" %in% names(orgs)) {
  orgs$Mission.Statement <- NA_character_
}

# Turns a Created Date into just its year, e.g. "2017", for the "Partner Since" field. 
format_partner_since <- function(created_date) {
  if (is.null(created_date) || length(created_date) == 0 || is.na(created_date)) {
    return(NA_character_)
  }
  format(created_date, "%Y")
}

cat_cols <- grep("^Category\\.[0-9]+$", names(orgs), value = TRUE)
orgs <- orgs |>
  mutate(
    Categories = apply(orgs[, cat_cols], 1, function(x) {
      vals <- x[!is.na(x) & x != ""]
      if (length(vals) == 0) NA_character_ else paste(vals, collapse = ", ")
    })
  )

# ── Focus area groups ─────────────────────────────────────────────────────────
group_map <- list(
  "Animal Welfare"                                  = "Animal Welfare",
  "Arts & Culture"                                   = "Arts & Culture",
  "Basic Needs & Material Assistance"                = "Basic Needs & Material Assistance",
  "Community Development & Organizational Capacity"  = "Community Development & Organizational Capacity",
  "Economic Stability & Workforce Development"       = "Economic Stability & Workforce Development",
  "Education & Learning"                             = "Education & Learning",
  "Environment & Sustainability"                     = "Environment & Sustainability",
  "Food Access & Food Security"                      = "Food Access & Food Security",
  "Health & Wellness"                                = "Health & Wellness",
  "Housing & Homelessness"                           = "Housing & Homelessness",
  "Human Services & Social Support"                  = "Human Services & Social Support",
  "Justice, Legal Services & Public Safety"          = "Justice, Legal Services & Public Safety",
  "Public Participation & Community Voice"           = "Public Participation & Community Voice",
  "Social Justice & Equity"                          = "Social Justice & Equity",
  "Youth Development"                                = "Youth Development"
)

cat_to_group <- setNames(
  rep(names(group_map), lengths(group_map)),
  unlist(group_map, use.names = FALSE)
)

# ── Skill area groups ──────────────────────────────────────────────────────
skill_group_map <- list(
  "Communications, Marketing & Design"       = "Communications, Marketing & Design",
  "Community Engagement & Facilitation"      = "Community Engagement & Facilitation",
  "Data, Evaluation & Research"              = "Data, Evaluation & Research",
  "Fundraising & Resource Development"       = "Fundraising & Resource Development",
  "Organizational Management & Operations"   = "Organizational Management & Operations",
  "Policy & Advocacy"                        = "Policy & Advocacy",
  "Program Design & Delivery"                = "Program Design & Delivery",
  "Teaching, Tutoring & Mentorship"          = "Teaching, Tutoring & Mentorship",
  "Technology, Web & Engineering"            = "Technology, Web & Engineering"
)

skill_to_group <- setNames(
  rep(names(skill_group_map), lengths(skill_group_map)),
  unlist(skill_group_map, use.names = FALSE)
)

# ── Projects ──────────────────────────────────────────────────────────────────

# Derives a fiscal year label (e.g. "FY25") from a completed-match date -
# fiscal year runs July 1 - June 30, so a date in Sept 2024 is FY25.
fy_label <- function(d) {
  yr     <- as.integer(format(d, "%Y"))
  mo     <- as.integer(format(d, "%m"))
  fy_end <- ifelse(mo >= 7, yr + 1, yr)
  ifelse(is.na(d), NA_character_, paste0("FY", sprintf("%02d", fy_end %% 100)))
}

# Display-name fix: "Internal Ginsberg Program" is now called
# "Ginsberg-Sponsored Program". Applied on load so every filter, match card,
# and choice list picks up the new name. Ideally also fix upstream in
# data_processing.R so the CSV itself is correct at the source.
rename_ginsberg_program <- function(x) {
  ifelse(!is.na(x) & trimws(x) == "Internal Ginsberg Program",
         "Ginsberg-Sponsored Program", x)
}

load_matches <- function(path = "Matches_Final.csv") {
  raw <- read.csv(path, check.names = FALSE)
  
  blank <- is.na(names(raw)) | names(raw) == ""
  if (any(blank)) names(raw)[blank] <- paste0("blank_col_", seq_len(sum(blank)))
  
  # Account Name is already fully resolved by data_processing.R (match-ID
  # join against the old lookup, manual overrides, name corrections,
  # district fallback) by the time it lands in this file - no need to
  # redo any of that here.
  raw <- raw |>
    mutate(
      Org       = `Account Name`,
      Project   = `Initiative: Initiative Name`,
      `UM Connection`     = rename_ginsberg_program(`UM Connection`),
      `Resource Offering` = rename_ginsberg_program(`Resource Offering`),
      Completed = parse_flexible_date(`Match Completed Date`),
      FY        = fy_label(Completed),
      # One key per individual match (Salesforce "Match Name"); falls back to
      # the row number if a name is missing so no match is lost or merged.
      Match     = ifelse(is.na(`Match: Match Name`) | trimws(as.character(`Match: Match Name`)) == "",
                         paste0("row", row_number()),
                         as.character(`Match: Match Name`))
    ) |>
    # Fully blank rows (no account) can't be attributed to a partner.
    filter(!is.na(Org), trimws(Org) != "")
  
  skill_rows <- raw |>
    tidyr::pivot_longer(
      cols      = c(`Skill Area 1`, `Skill Area 2`, `Skill Area 3`),
      values_to = "Category"
    ) |>
    filter(!is.na(Category), Category != "") |>
    transmute(Org, Project, Resource.Offering = `Resource Offering`,
              UM.Connection = `UM Connection`,
              Offering = NA_character_, Completed, FY, Category, Match)
  
  engagement_rows <- raw |>
    tidyr::pivot_longer(
      cols      = c(`Form of Engagement 1`, `Form of Engagement 2`,
                    `Form of Engagement 3`, `Form of Engagement 4`),
      values_to = "Offering"
    ) |>
    filter(!is.na(Offering), Offering != "") |>
    transmute(Org, Project, Resource.Offering = `Resource Offering`,
              UM.Connection = `UM Connection`,
              Offering, Completed, FY, Category = NA_character_, Match)
  
  # Matches with no Skill Area and no Form of Engagement still count as
  # matches (they used to vanish from every count).
  tagged_matches <- unique(c(skill_rows$Match, engagement_rows$Match))
  untagged_rows <- raw |>
    filter(!(Match %in% tagged_matches)) |>
    transmute(Org, Project, Resource.Offering = `Resource Offering`,
              UM.Connection = `UM Connection`,
              Offering = NA_character_, Completed, FY, Category = NA_character_, Match)
  
  bind_rows(skill_rows, engagement_rows, untagged_rows)
}

projects <- load_matches()
# ── Aggregated matches: one row per actual match ────────────────────────────

projects_agg <- projects |>
  mutate(skill_group = skill_to_group[Category]) |>
  group_by(Org, Project, FY) |>
  summarise(
    # Individual matches under this project in this fiscal year (e.g. six
    # tutors under one "Literacy Tutoring" initiative = 6).
    Match.Count = n_distinct(Match),
    Completed = if (all(is.na(Completed))) as.Date(NA) else min(Completed, na.rm = TRUE),
    # Resource Offering and UM Connection are both properties of the match.
    Resource.Offering = {
      vals <- unique(Resource.Offering[!is.na(Resource.Offering) & Resource.Offering != ""])
      if (length(vals) == 0) NA_character_ else vals[1]
    },
    UM.Connection = {
      vals <- unique(UM.Connection[!is.na(UM.Connection) & UM.Connection != ""])
      if (length(vals) == 0) NA_character_ else vals[1]
    },
    Skill.Areas = {
      vals <- unique(na.omit(skill_group))
      if (length(vals) == 0) NA_character_ else paste(sort(vals), collapse = "; ")
    },
    Forms.of.Engagement = {
      vals <- unique(Offering[!is.na(Offering) & Offering != ""])
      if (length(vals) == 0) NA_character_ else paste(sort(vals), collapse = "; ")
    },
    .groups = "drop"
  )

# ── Map data ──────────────────────────────────────────────────────────────────

orgs <- orgs |>
  mutate(
    primary_category = apply(pick(all_of(cat_cols)), 1, function(x) {
      vals <- x[!is.na(x) & x != ""]
      if (length(vals) == 0) NA_character_ else vals[[1]]
    }),
    primary_group = cat_to_group[primary_category]
  )

map_orgs <- orgs |>
  filter(!is.na(latitude), !is.na(longitude), !(Account.Name %in% no_geo_names))

# Accounts with no usable geographic data - shown in their own tab instead
orgs_with_fy2526_match <- unique(projects$Org[projects$FY %in% c("FY25", "FY26")])

problem_orgs <- orgs |>
  filter(Account.Name %in% no_geo_names) |>
  mutate(has_recent_match = Account.Name %in% orgs_with_fy2526_match) |>
  arrange(Account.Name)

# ── Filter choices ──────────────────────────────────────────────────────────

# "Last 2 fiscal years" - computed from whatever FY values exist in the matches data, so this stays correct as new FY sheets get added later.
recent_fys <- tail(sort(unique(projects$FY)), 2)

# Form of Engagement / Skill Area come from the matches data.
engagement_choices <- sort(unique(projects$Offering[!is.na(projects$Offering) & projects$Offering != ""]))
skill_choices       <- names(skill_group_map)

# School / College / Unit is match-level, not org-level. It is UM.Connection
scu_choices <- sort(unique(projects$UM.Connection[!is.na(projects$UM.Connection) & projects$UM.Connection != ""]))

# ── Color palette ─────────────────────────────────────────────────────────────

group_colors <- c(
  "Animal Welfare"                                  = "#bab0ac",
  "Arts & Culture"                                   = "#e15759",
  "Basic Needs & Material Assistance"                = "#926d59",
  "Community Development & Organizational Capacity"  = "#76b7b2",
  "Economic Stability & Workforce Development"       = "#f28e2b",
  "Education & Learning"                             = "#4e79a7",
  "Environment & Sustainability"                     = "#499894",
  "Food Access & Food Security"                      = "#edc948",
  "Health & Wellness"                                = "#59a14f",
  "Housing & Homelessness"                           = "#d37295",
  "Human Services & Social Support"                  = "#8cd17d",
  "Justice, Legal Services & Public Safety"          = "#b07aa1",
  "Public Participation & Community Voice"           = "#86bcb6",
  "Social Justice & Equity"                          = "#ff9d9a",
  "Youth Development"                                = "#79706e"
)

group_pal <- colorFactor(
  palette  = group_colors,
  domain   = names(group_map),
  na.color = "#aaaaaa"
)

# Picks white or near-black text, whichever has higher WCAG contrast on a
# given badge background (pastel group colors fail with white text).
text_on <- function(bg) {
  lum <- function(hex) {
    rgb <- grDevices::col2rgb(hex)[, 1] / 255
    lin <- ifelse(rgb <= 0.03928, rgb / 12.92, ((rgb + 0.055) / 1.055)^2.4)
    sum(c(0.2126, 0.7152, 0.0722) * lin)
  }
  contrast <- function(a, b) (max(a, b) + 0.05) / (min(a, b) + 0.05)
  l_bg <- lum(bg)
  if (contrast(1, l_bg) >= contrast(lum("#1a1a1a"), l_bg)) "#ffffff" else "#1a1a1a"
}

# Single uniform color for map markers (no longer tied to focus-area group)
marker_color <- "#00274C"

# ── Infographics data ───────────────────────────────────────────────────────

# -- Geographic classification -----------------------------------------
# No explicit country column in the source data, so this is inferred:
#   - "Unknown"            : accounts with no usable address at all
#   - "Southeast Michigan" : Billing State = MI AND falls inside a rough
#                            SE Michigan bounding box (Wayne/Oakland/Macomb/
#                            Washtenaw/Livingston/Monroe/St. Clair area).
#   - "Rest of Michigan"   : Billing State = MI, outside that box
#   - "USA (Other States)" : Billing State is a US state/territory, not MI
#   - "International"      : anything else (foreign address, or a Billing
#                            State that isn't a recognized US abbreviation)
us_state_abbrevs <- c(state.abb, "DC")
se_mi_box <- list(lat_min = 41.7, lat_max = 43.1, lon_min = -84.3, lon_max = -82.3)

geo_bucket_vec <- local({
  state <- orgs$Billing.State.Province
  lat   <- orgs$latitude
  lon   <- orgs$longitude
  
  in_se_mi <- !is.na(lat) & !is.na(lon) &
    lat >= se_mi_box$lat_min & lat <= se_mi_box$lat_max &
    lon >= se_mi_box$lon_min & lon <= se_mi_box$lon_max
  
  bucket <- case_when(
    orgs$Account.Name %in% no_geo_names        ~ "Unknown",
    !is.na(state) & state == "MI" & in_se_mi    ~ "Southeast Michigan",
    !is.na(state) & state == "MI"                ~ "Rest of Michigan",
    !is.na(state) & state %in% us_state_abbrevs ~ "USA (Other States)",
    TRUE                                          ~ "International"
  )
  bucket
})
orgs$Geo.Bucket <- geo_bucket_vec

geo_counts <- orgs |>
  count(Geo.Bucket, name = "n") |>
  arrange(match(Geo.Bucket, c("Southeast Michigan", "Rest of Michigan",
                              "USA (Other States)", "International", "Unknown")))

n_total        <- nrow(orgs)
n_se_mi        <- sum(orgs$Geo.Bucket == "Southeast Michigan")
n_mi_total     <- sum(orgs$Geo.Bucket %in% c("Southeast Michigan", "Rest of Michigan"))
n_usa_other    <- sum(orgs$Geo.Bucket == "USA (Other States)")
n_international <- sum(orgs$Geo.Bucket == "International")

# -- Top community priority areas (by number of distinct orgs involved) --
org_priority_groups <- apply(orgs[, cat_cols], 1, function(x) {
  vals   <- x[!is.na(x) & x != ""]
  groups <- unique(cat_to_group[vals])
  groups[!is.na(groups)]
})
priority_counts <- sort(table(unlist(org_priority_groups)), decreasing = TRUE)
top3_priorities <- head(priority_counts, 3)

# -- Matches leaderboard (all-time, from the FY25+FY26 matches data) -----
# The true all-time count lives in the Salesforce accounts file (Total.Matches).
# Matches_Final.csv only covers the FY25-FY26 export, so counting rows there
# is NOT all-time. Use Total.Matches when it has data; otherwise fall back to
# the FY25-26 count and label the chart honestly.
leaderboard_is_alltime <- any(!is.na(orgs$Total.Matches))

matches_leaderboard <- if (leaderboard_is_alltime) {
  orgs |>
    filter(!is.na(Total.Matches)) |>
    transmute(Org = Account.Name, Matches = as.integer(Total.Matches)) |>
    arrange(desc(Matches)) |>
    slice_head(n = 10)
} else {
  projects_agg |>
    filter(!is.na(Org), Org != "") |>
    count(Org, wt = Match.Count, name = "Matches") |>
    arrange(desc(Matches)) |>
    slice_head(n = 10)
}

leaderboard_title <- if (leaderboard_is_alltime) {
  "Partners With the Most Matches (All-Time)"
} else {
  paste0("Partners With the Most Matches (", paste(sort(unique(projects$FY)), collapse = " + "), " only)")
}

# -- Last-2-FY summary -----------------------------------------------------
recent_matches_agg <- projects_agg |> filter(FY %in% recent_fys)
n_recent_matches    <- sum(recent_matches_agg$Match.Count)

recent_by_fy <- recent_matches_agg |> count(FY, wt = Match.Count, name = "n")

recent_matches_grouped <- recent_matches_agg |>
  left_join(orgs |> select(Account.Name, primary_group), by = c("Org" = "Account.Name"))


top_priorities_recent <- recent_matches_grouped |>
  filter(!is.na(primary_group)) |> count(primary_group, wt = Match.Count, name = "n") |> arrange(desc(n))

top_skills_recent <- recent_matches_grouped |>
  filter(!is.na(Skill.Areas)) |>
  tidyr::separate_rows(Skill.Areas, sep = "; ") |>
  count(Skill.Areas, wt = Match.Count, name = "n") |> arrange(desc(n))

top_engagement_recent <- recent_matches_grouped |>
  filter(!is.na(Forms.of.Engagement)) |>
  tidyr::separate_rows(Forms.of.Engagement, sep = "; ") |>
  count(Forms.of.Engagement, wt = Match.Count, name = "n") |> arrange(desc(n))

geo_colors <- c(
  "Southeast Michigan"  = "#00274C",  # Blue
  "Rest of Michigan"    = "#407EC9",  # Arboretum Blue
  "USA (Other States)"  = "#D86018",  # Ross School Orange
  "International"       = "#702082",  # Ann Arbor Amethyst
  "Unknown"              = "#bbbbbb"
)

geo_counts <- geo_counts |>
  mutate(color = unname(geo_colors[Geo.Bucket]))

top3_priorities_df <- data.frame(
  Priority = names(top3_priorities),
  n        = as.integer(top3_priorities),
  stringsAsFactors = FALSE
)


brand_qualitative <- c("#00274C", "#FFCB05", "#9A3324", "#00B2A9", "#D86018",
                       "#702082", "#407EC9", "#59a14f", "#e15759", "#926d59")

bar_colors_for <- function(n) {
  rep(brand_qualitative, length.out = n)
}

# ── Chart helpers ────────────────────────────────────────────────────────

# Charts are plain HTML/SVG (no plotly): they load instantly, work in
# Shinylive/WebAssembly, and are readable by screen readers as-is.

html_hbar <- function(df, cat_col, val_col, colors = "#00274C", unit_label = "match") {
  df   <- df[order(-df[[val_col]]), , drop = FALSE]   # biggest bar on top
  cats <- as.character(df[[cat_col]])
  vals <- df[[val_col]]
  
  bar_colors <- if (length(colors) > 1) {
    if (!is.null(names(colors))) unname(colors[cats]) else rep(colors, length.out = length(cats))
  } else {
    rep(colors, length(cats))
  }
  bar_colors[is.na(bar_colors)] <- "#cccccc"
  mx <- max(vals, 1)
  
  tags$div(
    class = "hbar-chart", role = "list",
    lapply(seq_along(cats), function(i) {
      tags$div(
        class = "hbar-row", role = "listitem",
        title = paste0(cats[i], ": ", vals[i], " ", unit_label, if (vals[i] != 1) "s" else ""),
        tags$div(class = "hbar-label", cats[i]),
        tags$div(
          class = "hbar-bar",
          tags$div(class = "hbar-fill",
                   style = paste0("width:", round(vals[i] / mx * 80, 1), "%;background:", bar_colors[i], ";")),
          tags$span(class = "hbar-value", vals[i])
        )
      )
    })
  )
}

html_donut <- function(df, label_col, val_col, colors) {
  labels <- as.character(df[[label_col]])
  vals   <- df[[val_col]]
  total  <- sum(vals)
  cols   <- unname(colors[labels]); cols[is.na(cols)] <- "#cccccc"
  pct    <- vals / total * 100
  start  <- 25 - c(0, cumsum(pct))[seq_along(pct)]   # first slice starts at 12 o'clock
  r      <- 15.91549430918954                          # circumference = 100
  
  slices <- lapply(seq_along(vals), function(i) {
    tag("circle", list(
      cx = "21", cy = "21", r = r, fill = "transparent",
      stroke = cols[i], `stroke-width` = "6",
      `stroke-dasharray` = paste(pct[i], 100 - pct[i]),
      `stroke-dashoffset` = start[i],
      tag("title", list(paste0(labels[i], ": ", vals[i])))
    ))
  })
  
  svg <- tag("svg", list(
    class = "donut-svg", viewBox = "0 0 42 42", role = "img",
    `aria-label` = paste0("Where our partners are located: ",
                          paste0(labels, " ", vals, collapse = "; ")),
    slices,
    tag("text", list(x = "21", y = "21.2", `text-anchor` = "middle",
                     `dominant-baseline` = "middle", `font-size` = "6.5",
                     `font-weight` = "700", fill = "#00274C",
                     format(total, big.mark = ","))),
    tag("text", list(x = "21", y = "26", `text-anchor` = "middle",
                     `font-size` = "2.6", fill = "#555555", "partners"))
  ))
  
  legend <- tags$ul(
    class = "donut-legend",
    lapply(seq_along(vals), function(i) {
      tags$li(
        tags$span(class = "donut-swatch", style = paste0("background:", cols[i], ";")),
        tags$span(
          tags$strong(vals[i]), " ", labels[i],
          tags$span(style = "color:#6b6b6b;",
                    paste0(" (", ifelse(pct[i] < 1, "<1", round(pct[i])), "%)"))
        )
      )
    })
  )
  
  tags$div(class = "donut-wrap", svg, legend)
}

selected_tags_ui <- function(values, colors = NULL) {
  if (is.null(values) || length(values) == 0) return(NULL)
  tags$div(
    class = "selected-tags-row",
    lapply(values, function(v) {
      style <- if (!is.null(colors) && !is.na(colors[v])) {
        paste0("background:", colors[v], "; color:", text_on(colors[v]), ";")
      } else {
        ""
      }
      tags$span(class = "selected-tag", style = style, v)
    })
  )
}

stat_tile <- function(number, label, color = "#00274C") {
  tags$div(
    class = "stat-tile",
    tags$div(class = "stat-number", style = paste0("color:", color, ";"), number),
    tags$div(class = "stat-label", label)
  )
}


field_table <- function(rows) {
  th_style <- "text-align:left;padding:6px 10px;border-bottom:2px solid #e8edf2;color:#00274C;font-size: 15px;text-transform:uppercase;letter-spacing:0.05em;"
  td1_style <- "padding:7px 10px;border-bottom:1px solid #f0f2f5;font-weight:600;color:#333;white-space:nowrap;vertical-align:top;"
  td2_style <- "padding:7px 10px;border-bottom:1px solid #f0f2f5;color:#555;line-height:1.5;"
  tags$table(
    style = "width:100%; border-collapse:collapse; font-size: 15px;",
    tags$thead(
      tags$tr(tags$th(scope = "col", style = th_style, "Field"), tags$th(scope = "col", style = th_style, "Description"))
    ),
    tags$tbody(
      lapply(rows, function(r) {
        tags$tr(tags$td(style = td1_style, r[[1]]), tags$td(style = td2_style, r[[2]]))
      })
    )
  )
}

# ── Tooltip / popup builders ──────────────────────────────────────────────────

make_label <- function(data) {
  lapply(seq_len(nrow(data)), function(i) {
    o       <- data[i, ]
    grp     <- o$primary_group
    grp_col <- if (!is.na(grp)) group_pal(grp) else "#888888"
    
    status_line <- if (!is.na(o$Ginsberg.Partner.Status) && o$Ginsberg.Partner.Status != "")
      paste0("<div style='font-size: 15px;color:#666;margin-top:2px;'>",
             o$Ginsberg.Partner.Status, " Partner</div>")
    else ""
    
    group_line <- if (!is.na(grp))
      paste0("<div style='margin-top:5px;'><span style='background:", grp_col,
             ";color:", text_on(grp_col), ";padding:2px 9px;border-radius:20px;font-size: 15px;font-weight:600;'>",
             grp, "</span></div>")
    else ""
    
    city_line <- if (!is.na(o$Billing.City) && o$Billing.City != "")
      paste0("<div style='font-size: 15px;color:#6b6b6b;margin-top:4px;'>",
             o$Billing.City, ", ", o$Billing.State.Province, "</div>")
    else ""
    
    HTML(paste0(
      "<div style='font-family:Roboto Condensed,sans-serif;padding:5px 7px;min-width:170px;'>",
      "<strong style='font-size: 15px;color:#1a1a1a;'>", htmlEscape(o$Account.Name), "</strong>",
      status_line, group_line, city_line,
      "</div>"
    ))
  })
}

make_popup <- function(o) {
  grp     <- o$primary_group
  grp_col <- if (!is.na(grp)) group_pal(grp) else "#888888"
  
  status_badge <- if (!is.na(o$Ginsberg.Partner.Status) && o$Ginsberg.Partner.Status != "") {
    bg  <- if (o$Ginsberg.Partner.Status == "Active") "#198754" else "#e6a817"
    txt <- if (o$Ginsberg.Partner.Status == "Active") "#fff" else "#1a1a1a"
    paste0("<span style='background:", bg, ";color:", txt,
           ";padding:3px 10px;border-radius:20px;font-size: 15px;font-weight:700;margin-right:5px;'>",
           o$Ginsberg.Partner.Status, "</span>")
  } else ""
  
  group_badge <- if (!is.na(grp))
    paste0("<span style='background:", grp_col,
           ";color:", text_on(grp_col), ";padding:3px 10px;border-radius:20px;font-size: 15px;font-weight:700;'>",
           grp, "</span>")
  else ""
  
  has_zip <- !is.na(o$Billing.Zip.Postal.Code) && o$Billing.Zip.Postal.Code != ""
  addr_line <- if (!is.na(o$Billing.Address.Line.1) && o$Billing.Address.Line.1 != "")
    paste0("<div style='font-size: 15px;color:#555;margin-top:8px;line-height:1.45;'>",
           htmlEscape(o$Billing.Address.Line.1), "<br>",
           htmlEscape(o$Billing.City), ", ", o$Billing.State.Province,
           if (has_zip) paste0(" ", o$Billing.Zip.Postal.Code), "</div>")
  else ""
  
  website_line <- if (!is.na(o$Website) && o$Website != "")
    paste0("<div style='margin-top:7px;'><a href='", o$Website,
           "' target='_blank' rel='noopener' style='font-size: 15px;color:#4e79a7;text-decoration:none;'>",
           "<span aria-hidden='true'>\U0001F517</span> ", htmlEscape(o$Website),
           "<span class='visually-hidden'> (opens in a new tab)</span></a></div>")
  else ""
  
  # ── Stats: all-time matches + partnership length ─────────────────────
  matches_text <- if (!is.na(o$Total.Matches))
    paste0("<strong style='color:#1a1a1a;'>", o$Total.Matches, "</strong> all-time match",
           if (o$Total.Matches != 1) "es" else "")
  else
    "<span style='color:#6b6b6b;font-style:italic;'>All-time match count coming soon</span>"
  
  since_text <- if (!is.na(o$Created.Date))
    paste0("<strong style='color:#1a1a1a;'>", format_partner_since(o$Created.Date), "</strong>")
  else
    "<span style='color:#6b6b6b;font-style:italic;'>Partnership length coming soon</span>"
  
  stats_line <- paste0(
    "<div style='font-size: 15px;color:#555;margin-top:8px;line-height:1.6;'>",
    matches_text, " &nbsp;\u2022&nbsp; ", since_text,
    "</div>"
  )
  
  HTML(paste0(
    "<div style='font-family:Roboto Condensed,sans-serif;min-width:250px;max-width:320px;padding:6px 2px;'>",
    "<div style='font-size: 15px;font-weight:700;color:#00274C;line-height:1.25;margin-bottom:9px;'>",
    htmlEscape(o$Account.Name), "</div>",
    "<div style='margin-bottom:4px;'>", status_badge, group_badge, "</div>",
    addr_line, website_line, stats_line,
    "<div style='font-size: 15px;color:#6b6b6b;margin-top:10px;border-top:1px solid #f0f0f0;padding-top:7px;'>",
    "See sidebar for full details &amp; matches &rarr;</div>",
    "</div>"
  ))
}

# ── Theme ─────────────────────────────────────────────────────────────────────

app_theme <- bs_theme(
  version      = 5,
  primary      = "#00274C",
  secondary    = "#FFCB05",
  success      = "#59a14f",
  info         = "#4e79a7",
  bg           = "#f0f2f5",
  fg           = "#1a1a1a",
  "navbar-bg"               = "#00274C",
  "navbar-dark-color"       = "rgba(255,255,255,0.85)",
  "navbar-dark-hover-color" = "#FFCB05",
  "navbar-dark-active-color"= "#FFCB05",
  "navbar-dark-brand-color" = "#ffffff",
  "font-size-base"          = "1rem",
  "border-radius"           = "0.5rem",
  "border-radius-sm"        = "0.3rem",
  "card-border-width"       = "0",
  "card-box-shadow"         = "0 2px 14px rgba(0,0,0,0.07)",
  base_font    = font_collection("Roboto Condensed", "sans-serif"),
  heading_font = font_collection("Roboto Condensed", "sans-serif")
)

# ── About popup ───────────────────────────────────────────────────────────────
# Shown automatically when the page first loads, and reopenable from the
# "About this map" link at the bottom of the Map sidebar.
about_map_box <- div(class = "about-box about-box-modal",
                     tags$p("The Ginsberg Center began tracking community partner relationships in Salesforce in 2017.
                  The data on this map comes from those Salesforce records, so the earliest relationship
                  that may appear is January 2017."),
                     tags$p("This map represents relationships documented in our Salesforce system and is not a
                  complete history of the Ginsberg Center\u2019s work with community partners. Ginsberg
                  Center has worked with communities and organizations for many years prior to adopting
                  Salesforce, and some of our current relationships began before 2017. Likewise, some
                  former community partners may no longer be active or may not appear because of how
                  relationships are recorded in Salesforce."),
                     tags$p("As a result, the number of years shown for a relationship may not reflect the full
                  length of our relationship with a community partner. A relationship that began before
                  2017, for example, may appear as beginning in 2017 because that is the earliest point
                  represented in this dataset."),
                     tags$p("We share this map as a way to visualize the community partnerships documented in our
                  current data, not to define the full history, depth, or significance of Ginsberg
                  Center\u2019s relationships with communities.")
)

about_modal <- function() {
  modalDialog(
    title     = "About the Map",
    about_map_box,
    size      = "l",
    easyClose = TRUE,
    footer    = tags$button(
      type = "button", class = "btn btn-primary",
      `data-dismiss` = "modal", `data-bs-dismiss` = "modal",
      style = "background:#00274C; border-color:#00274C; color:#ffffff; font-weight:600;",
      "Close and explore the map"
    )
  )
}

# ── UI ────────────────────────────────────────────────────────────────────────

ui <- page_navbar(
  id       = "main_nav",
  window_title = "Ginsberg Center Community Partners Map",
  title    = tags$span(
    class = "brand-wrap",
    style = "display:flex; align-items:end; gap:16px;",
    tags$img(id = "brand-logo", src = "Edward-Ginsberg-Center_web-logo.png", height = "50", alt = "Edward Ginsberg Center logo", style = "display:block; margin-left: 70px;"),
    tags$span(
      class = "brand-text",
      style = "font-weight:700; letter-spacing:-0.2px; color:rgba(255,255,255,0.85); font-size: 16px;",
      "Community Partners"
    )
  ),
  theme    = app_theme,
  fillable = c("Map", "Accounts with No Geographic Data"),
  
  # ── Head: global CSS + listbox JS ─────────────────────────────────────────
  header = tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Roboto+Condensed:wght@400;500;600;700;800&display=swap"),
    tags$style(HTML("

      /* ── Smoother sidebar collapse/expand ──────────────────────────────
         bslib exposes these as CSS variables specifically so the built-in
         collapse animation can be tuned without fighting its internals. */
      :root {
        --bslib-sidebar-transition-duration: 0.32s;
        --bslib-sidebar-transition-easing-x: cubic-bezier(0.4, 0, 0.2, 1);
      }

      /* ── Global text size ─────────────────────────────────────────────
         Every font-size in this app (sidebar labels, badges, popups,
         match cards, tables, etc.) is now set as an explicit px value of
         at least 16px/12pt, rather than rem relative to this root - that
         was flipped deliberately so text can't quietly shrink below a
         readable size if this root or a parent element's size changes.
         This root size itself still only affects truly unstyled text
         (default Bootstrap elements with no font-size override, which
         is covered by font-size-base in the theme above instead). */
      html { font-size: 15px; }

      /* ── Roboto Condensed everywhere ───────────────────────────────────────
         The theme sets it as the base and heading font; this also covers
         form controls, the map (labels, popups, legend), modals, and
         tables. Icon fonts are deliberately left alone. */
      body, button, input, select, textarea, option, table, .modal, .navbar,
      .leaflet-container, .leaflet-popup-content, .leaflet-tooltip,
      .info.legend, .dataTables_wrapper, .selectize-input, .selectize-dropdown {
        font-family: 'Roboto Condensed', sans-serif;
      }

      /* ── Base layout stabilization ────────────────────────────────────
         Without an explicit height/width here, html/body only take the
         height of their content by default. The map's 'fillable' height
         (100% cascaded down from here) and the navbar's 100% width can
         then both get measured against a stale/incorrect size on mobile,
         depending on timing - this is what was collapsing the map to
         near-zero height and intermittently leaving the navbar short of
         full width. overflow-x: hidden also guards against any one
         element (even briefly, mid-layout) pushing the whole page wider
         than the viewport, which throws off every percentage below it. */
      html, body {
        height: 100%;
        width: 100%;
        margin: 0;
        overflow-x: hidden;
      }

      /* ── Force height through bslib's sidebar layout at every width ────
         layout_sidebar() switches the sidebar to an overlay below bslib's
         own internal breakpoint, and that switch is handled entirely by
         bslib's own CSS - the html-fill-item/html-fill-container classes
         added to our own map div/card further below only cascade height
         DOWN from an ancestor that already has one. If this ancestor
         (bslib's own grid/main wrapper) loses its definite height at that
         breakpoint, nothing below it can recover it. Forcing it here
         directly, at every width, is the actual fix for the map
         collapsing specifically when the window narrows past that point. */
      .bslib-sidebar-layout {
        height: 100% !important;
        min-height: 0 !important;
      }
      .bslib-sidebar-layout > .main {
        height: 100% !important;
        min-height: 0 !important;
      }

      /* ── Navbar: tall navy logo band + maize nav-link band underneath ──
         (mirrors the Ginsberg Center site's own header structure) */
      .navbar {
        width: 100%;
        padding: 0 !important;
        box-shadow: 0 2px 10px rgba(0,0,0,0.18);
      }
      .navbar > .container-fluid {
        flex-wrap: wrap;
        padding: 0 !important;
        align-items: stretch;
      }
      /* Row 1: navy brand/logo band - tall, full width */
      .navbar-brand {
        width: 100%;
        margin: 0 !important;
        padding: 26px 72px !important;
        background: #00274C;
      }
      /* Row 2: maize nav-link band - full width, sits under the logo band */
      .navbar-collapse {
        width: 100%;
        background: #FFCB05;
        border-top: 3px solid #E8B900;
      }
      .navbar-nav {
        width: 100%;
        padding: 0 55px;
      }
      .navbar-nav .nav-link {
        font-weight: 700; font-size: 15px; padding: 0.85rem 1.1rem;
        color: #1a1a1a !important;
      }
      .navbar-nav .nav-link:hover { color: #00274C !important; background: rgba(0,0,0,0.05); }
      .navbar-nav .nav-link.active {
        color: #00274C !important;
        background: rgba(0,0,0,0.07);
        text-decoration: underline;
        text-decoration-color: #00274C;
        text-decoration-thickness: 2px;
      }
      .navbar-toggler { margin: 20px 32px; }
      /* Logo + title act as a home button back to the map */
      .brand-wrap { cursor: pointer; }

      /* ── HTML charts (bars + donut) ───────────────────────────────────── */
      .hbar-row { display: grid; grid-template-columns: minmax(90px, 42%) 1fr; gap: 10px; align-items: center; padding: 4px 0; }
      .hbar-label { font-size: 15px; color: #333; line-height: 1.25; }
      .hbar-bar { display: flex; align-items: center; gap: 8px; min-width: 0; }
      .hbar-fill { height: 20px; border-radius: 4px; min-width: 3px; flex: 0 0 auto; }
      .hbar-value { font-size: 15px; font-weight: 700; color: #1a1a1a; }
      .donut-wrap { display: flex; flex-wrap: wrap; align-items: center; justify-content: center; gap: 20px; padding: 6px 0; }
      .donut-svg { width: 210px; height: 210px; flex: 0 0 auto; }
      .donut-legend { list-style: none; margin: 0; padding: 0; font-size: 15px; }
      .donut-legend li { display: flex; align-items: center; gap: 8px; margin-bottom: 6px; color: #333; }
      .donut-swatch { width: 14px; height: 14px; border-radius: 3px; flex: 0 0 auto; }

      /* ── Accessibility helpers ────────────────────────────────────────── */
      label.control-label:has(> .visually-hidden) { margin: 0; }
      /* Form-control borders need 3:1 contrast against the page (WCAG 1.4.11) */
      .selectize-input, .form-control, .form-select { border-color: #767676 !important; }
      .form-check-input { border-color: #767676; }
      .org-detail-drawer:focus { outline: none; }
      @media (prefers-reduced-motion: reduce) {
        :root { --bslib-sidebar-transition-duration: 0s; }
        .org-detail-drawer, .leaflet-interactive, .close-panel-btn {
          transition: none !important;
        }
        .leaflet-interactive:hover, .leaflet-interactive:active { transform: none; }
      }

      /* ── Cards ──────────────────────────────────────────────────────── */
      .card { border: none !important; box-shadow: 0 2px 14px rgba(0,0,0,0.07); }

      /* ── Sidebar ────────────────────────────────────────────────────── */
      .bslib-sidebar-layout > .sidebar { background: #ffffff !important; border-right: 1px solid #e4e8ee; }
      .sidebar-section-label {
        font-size: 15px; font-weight: 700; text-transform: uppercase;
        letter-spacing: 0.09em; color: #00274C; margin: 0 0 6px 0;
      }

      /* ── Community Priority / Engagement / Skill / SCU listboxes ──────── */
      #priority_filter, #engagement_filter, #skill_filter, #scu_filter {
        border-radius: 8px !important; border: 1px solid #767676 !important;
        font-size: 15px; overflow-y: auto;
      }
      #priority_filter option, #engagement_filter option,
      #skill_filter option, #scu_filter option { padding: 7px 10px; line-height: 1.5; }
      #priority_filter option:checked, #engagement_filter option:checked,
      #skill_filter option:checked, #scu_filter option:checked { filter: brightness(0.78) !important; }

      /* ── Radio buttons ──────────────────────────────────────────────── */
      .form-check-input:checked { background-color: #00274C !important; border-color: #00274C !important; }

      /* ── Map popup ──────────────────────────────────────────────────── */
      .leaflet-popup-content-wrapper {
        border-radius: 12px !important;
        box-shadow: 0 6px 28px rgba(0,0,0,0.15) !important;
        padding: 0 !important;
        overflow: hidden;
      }
      .leaflet-popup-content { margin: 15px 18px !important; }
      .leaflet-popup-tip-container { display: none !important; }
      .leaflet-popup-close-button {
        top: 8px !important; right: 10px !important;
        font-size: 17px !important; color:#6b6b6b !important;
      }

      /* ── Map legend ─────────────────────────────────────────────────── */
      .info.legend {
        background: rgba(255,255,255,0.95) !important;
        border-radius: 10px !important;
        box-shadow: 0 2px 12px rgba(0,0,0,0.12) !important;
        font-size: 15px !important;
        padding: 10px 14px !important;
        line-height: 1.6 !important;
      }

      /* ── About box ──────────────────────────────────────────────────── */
      .about-box {
        background: #f0f4f8;
        border-radius: 8px;
        padding: 13px 15px;
        border-left: 4px solid #00274C;
        margin-bottom: 12px;
      }
      .about-title {
        font-weight: 700; font-size: 15px; color: #00274C; margin-bottom: 9px;
      }
      .about-box p {
        font-size: 15px; color: #444; line-height: 1.55; margin-bottom: 7px;
      }
      .about-box p:last-child { margin-bottom: 0; }

      /* ── About popup: tighter margins, no blue accent line ───────────── */
      .about-box.about-box-modal {
        border-left: none;
        padding: 6px 8px;
        margin-bottom: 0;
      }
      .modal-body:has(.about-box-modal) { padding: 8px 12px; }
      .modal-header:has(+ .modal-body .about-box-modal) { padding: 10px 14px; }
      .modal-footer:has(~ .modal-body .about-box-modal),
      .modal-body:has(.about-box-modal) + .modal-footer { padding: 8px 12px; }

      /* ── Instruction box ────────────────────────────────────────────── */
      .instruction-box {
        background: #e8f0fe; border-radius: 8px;
        padding: 10px 13px; margin-top: 4px;
        font-size: 15px; color: #1a3a6b; line-height: 1.45;
      }

      /* ── Small helper text under a filter heading ───────────────────── */
      .filter-help {
        font-size: 15px; color:#6b6b6b; margin: 0 0 8px 0; line-height: 1.4;
      }

      /* ── Org panel ──────────────────────────────────────────────────── */
      .org-name {
        font-size: 15px; font-weight: 700; color: #00274C;
        line-height: 1.3; margin-bottom: 3px;
      }
      .org-website {
        font-size: 15px; color: #4e79a7 !important;
        text-decoration: none !important; display: block; margin-bottom: 5px;
      }
      .org-website:hover { text-decoration: underline !important; }

      /* ── Match cards ────────────────────────────────────────────────── */
      .match-card {
        background: #f7f9fc; border-radius: 8px;
        padding: 11px 13px; margin-bottom: 9px;
        border-left: 4px solid #dee2e6;
      }
      .match-card.fy25 { border-left-color: #4e79a7; }
      .match-card.fy26 { border-left-color: #b8940a; }

      /* ── Map markers: make them read as clickable buttons ────────────── */
      .leaflet-interactive {
        cursor: pointer !important;
        transition: filter 0.12s ease-out, transform 0.12s ease-out;
        transform-box: fill-box;
        transform-origin: center;
      }
      .leaflet-interactive:hover {
        filter: brightness(1.12) drop-shadow(0 2px 5px rgba(0,0,0,0.45));
        transform: scale(1.15);
      }
      .leaflet-interactive:active {
        transform: scale(0.95);
      }
      .leaflet-marker-cluster { cursor: pointer !important; }

      /* ── Selected-value chips under each multi-select filter ─────────── */
      .selected-tags-row {
        display: flex; flex-wrap: wrap; gap: 6px;
        margin-top: 8px; margin-bottom: 4px;
      }
      .selected-tag {
        display: inline-block; font-size: 15px; font-weight: 600;
        padding: 3px 10px; border-radius: 20px;
        background: #eef1f5; color: #00274C;
        white-space: nowrap;
      }

      /* ── Live result count pill (top of Filters section) ─────────────── */
      .result-count-pill {
        font-size: 15px; color: #444; background: #f0f4f8;
        border-radius: 8px; padding: 8px 12px; margin-bottom: 14px;
      }
      .result-count-pill strong { color: #00274C; font-size: 15px; }
      .result-count-pill.result-count-zero {
        background: #fdf3e7; color: #9a5b00; font-weight: 600;
      }

      /* ── Org detail drawer: overlays the map's right edge instead of
             permanently reserving column width ─────────────────────────── */
      .org-detail-drawer {
        position: absolute;
        top: 0; right: 0; bottom: 0;
        width: 400px;
        max-width: 92%;
        background: #ffffff;
        box-shadow: -6px 0 20px rgba(0,0,0,0.18);
        z-index: 1200;
        overflow-y: auto;
        padding: 18px 20px;
        border-left: 1px solid #e4e8ee;
        transform: translateX(100%);
        opacity: 0;
        pointer-events: none;
        transition: transform 0.32s cubic-bezier(0.4, 0, 0.2, 1),
                    opacity 0.24s ease;
      }
      .org-detail-drawer.open {
        transform: translateX(0);
        opacity: 1;
        pointer-events: auto;
      }
      .map-hint-pill {
        position: absolute;
        left: 16px; bottom: 16px;
        z-index: 900;
        background: rgba(255,255,255,0.95);
        border: 1px solid #e4e8ee;
        border-radius: 20px;
        padding: 7px 14px;
        font-size: 15px;
        color: #555;
        box-shadow: 0 2px 10px rgba(0,0,0,0.12);
        pointer-events: none;
      }

      /* ── Close button under the org detail panel ──────────────────────── */
      .close-panel-btn {
        display: inline-flex;
        align-items: center;
        gap: 5px;
        font-size: 15px;
        font-weight: 600;
        color: #666 !important;
        text-decoration: none !important;
        padding: 5px 12px;
        border-radius: 20px;
        border: 1px solid #dde2e8;
        transition: background 0.12s ease-out, color 0.12s ease-out;
      }
      .close-panel-btn:hover {
        background: #f0f4f8;
        color: #00274C !important;
      }

      /* ── Nav tabs in sidebar ────────────────────────────────────────── */
      .nav-tabs { border-bottom: 2px solid #e8edf2 !important; }
      .nav-tabs .nav-link {
        font-size: 15px; font-weight: 500; color: #666;
        border: none !important; padding: 6px 12px;
      }
      .nav-tabs .nav-link.active {
        font-weight: 700; color: #00274C !important;
        border-bottom: 2px solid #00274C !important;
        background: transparent !important;
      }
      .nav-tabs .nav-link:hover { color: #00274C; background: transparent; }

      /* ── Infographics ──────────────────────────────────────────────── */
      .infographic-section-title {
        font-size: 15px; font-weight: 700; color: #00274C;
        margin-bottom: 14px; padding-bottom: 8px;
        border-bottom: 2px solid #FFCB05;
      }
      .stat-tile-row {
        display: flex; gap: 12px; flex-wrap: wrap; margin-bottom: 22px;
      }
      .stat-tile {
        flex: 1 1 140px;
        background: #f7f9fc;
        border-radius: 10px;
        padding: 14px 12px;
        text-align: center;
        border: 1px solid #eef1f5;
      }
      .stat-number { font-size: 26px; font-weight: 800; line-height: 1.1; }
      .stat-label {
        font-size: 15px; font-weight: 600; color:#6b6b6b;
        text-transform: uppercase; letter-spacing: 0.06em; margin-top: 5px;
      }
      .chart-card-title {
        font-size: 15px; font-weight: 700; color: #00274C;
        text-transform: uppercase; letter-spacing: 0.06em;
        margin-bottom: 8px;
      }
      .chart-panel {
        background: #ffffff; border: 1px solid #eef1f5; border-radius: 10px;
        padding: 14px 16px; height: 100%;
      }

      /* ── DT tables: let them scroll horizontally instead of overflowing
             the viewport width on narrow screens ─────────────────────────── */
      .dataTables_wrapper { overflow-x: auto; width: 100%; }

      /* ── Mobile layout ─────────────────────────────────────────────────
             Everything above assumes a desktop-width window (the logo
             margin, navbar padding, and drawer width in particular are all
             fixed px values). This breakpoint pulls those back in so the
             page doesn't scroll sideways on a phone; bslib's own sidebar
             (collapsible drawer) and plotly charts are already responsive
             on their own and don't need help here. ────────────────────── */
      @media (max-width: 768px) {
        html { font-size: 15px; }

        .navbar-brand {
          padding: 14px 16px !important;
        }
        .brand-wrap { gap: 10px !important; }
        #brand-logo {
          height: 34px !important;
          margin-left: 0 !important;
        }
        .brand-text { font-size: 15px !important; }

        .navbar-nav { padding: 0 10px !important; }
        .navbar-nav .nav-link {
          padding: 0.7rem 0.85rem !important;
          font-size: 15px !important;
        }
        .navbar-toggler { margin: 10px 14px !important; }

        /* Org detail drawer: take the full screen instead of a fixed
           400px panel, which would otherwise leave barely any of the
           map visible next to it. */
        .org-detail-drawer {
          width: 100% !important;
          max-width: 100% !important;
        }

        .about-box, .instruction-box { padding: 11px 13px; }

        .stat-tile-row { gap: 8px; }
        .stat-tile { flex: 1 1 45%; }

        /* Give listboxes (Community Priority, Skill Area, etc.) a bit
           less height so the sidebar doesn't turn into one long scroll
           before you even reach the map/table on a small screen. */
        #priority_filter { height: 140px !important; }
        #skill_filter, #engagement_filter, #scu_filter { height: 110px !important; }
      }

    ")),
    tags$script(HTML("
      $(document).ready(function() {
        var groupColors = {
          'Animal Welfare':                                 '#bab0ac',
          'Arts & Culture':                                  '#e15759',
          'Basic Needs & Material Assistance':               '#926d59',
          'Community Development & Organizational Capacity': '#76b7b2',
          'Economic Stability & Workforce Development':      '#f28e2b',
          'Education & Learning':                            '#4e79a7',
          'Environment & Sustainability':                    '#499894',
          'Food Access & Food Security':                     '#edc948',
          'Health & Wellness':                               '#59a14f',
          'Housing & Homelessness':                          '#d37295',
          'Human Services & Social Support':                 '#8cd17d',
          'Justice, Legal Services & Public Safety':         '#b07aa1',
          'Public Participation & Community Voice':          '#86bcb6',
          'Social Justice & Equity':                         '#ff9d9a',
          'Youth Development':                               '#79706e'
        };
        function readableText(hex) {
          function lin(c) { c = c / 255; return c <= 0.03928 ? c / 12.92 : Math.pow((c + 0.055) / 1.055, 2.4); }
          var L = 0.2126 * lin(parseInt(hex.substr(1, 2), 16)) +
                  0.7152 * lin(parseInt(hex.substr(3, 2), 16)) +
                  0.0722 * lin(parseInt(hex.substr(5, 2), 16));
          var whiteContrast = 1.05 / (L + 0.05);
          var darkContrast  = (L + 0.05) / (0.0103 + 0.05);
          return whiteContrast >= darkContrast ? '#ffffff' : '#1a1a1a';
        }
        $('#priority_filter option').each(function() {
          var col = groupColors[$(this).val()];
          if (col) {
            $(this).css({ 'background-color': col, 'color': readableText(col), 'font-weight': '600' });
          }
        });
      });

      // Slide the org detail drawer open/closed. The container itself is
      // always in the DOM (see #org-detail-drawer) - only this class
      // toggles, which is what lets the CSS transition play both ways
      // instead of the panel just popping in/out.
      // Clicking the logo/title sends the person back to the map home view.
      $(document).on('click', '.brand-wrap', function(e) {
        e.preventDefault();
        Shiny.setInputValue('go_home', Date.now(), {priority: 'event'});
      });

      Shiny.addCustomMessageHandler('toggleOrgDrawer', function(open) {
        var el = document.getElementById('org-detail-drawer');
        if (!el) return;
        el.classList.toggle('open', open);
        el.setAttribute('aria-hidden', open ? 'false' : 'true');
        // Move keyboard/screen-reader focus into the panel when it opens.
        if (open) { setTimeout(function() { el.focus({preventScroll: true}); }, 350); }
      });

      // Escape closes the organization panel (keyboard users).
      $(document).on('keydown', function(e) {
        if (e.key === 'Escape') { $('#deselect_org').click(); }
      });

      // Declare the page language for screen readers.
      document.documentElement.setAttribute('lang', 'en');

      // Leaflet measures its container's size once, the moment it first
      // renders, and caches it - it does NOT notice on its own if that
      // size was wrong or changes later. On mobile, this app's layout
      // (collapsible sidebar, navbar that wraps to two rows, bslib's
      // fillable height calculation) can still be settling after Leaflet's
      // first render, which is what was collapsing the map to near-zero
      // height. Telling it to re-measure on resize/orientation change,
      // and once more shortly after load to catch that initial settling,
      // fixes both - sized correctly from here on regardless of when the
      // surrounding layout actually finishes.
      function fixMapSize() {
        var widget = HTMLWidgets.find('#map');
        if (!widget || !widget.getMap) return;
        var map = widget.getMap();
        if (map) map.invalidateSize();
      }
      $(document).ready(function() {
        setTimeout(fixMapSize, 400);
        setTimeout(fixMapSize, 1000);
      });
      $(window).on('resize orientationchange', function() {
        setTimeout(fixMapSize, 200);
        setTimeout(fixMapSize, 600);
      });
    "))
  ),
  
  # ── Map tab ──────────────────────────────────────────────────────────────
  nav_panel(
    "Map",
    layout_sidebar(
      fillable = TRUE,
      sidebar = sidebar(
        bg      = "white",
        width   = 400,
        open    = list(desktop = "open", mobile = "closed"),
        padding = "16px",
        tags$div(class = "instruction-box", style = "margin-bottom:18px;",
                 tags$strong("Click a marker"), " on the map to view organization details and matched projects."
        ),
        
        # ── Organization search: jump straight to an account on the map ──
        tags$p(class = "sidebar-section-label", "Find an Organization"),
        selectizeInput(
          "org_search", label = tags$span(class = "visually-hidden", "Search for an organization by name"),
          choices  = c("", sort(unique(map_orgs$Account.Name))),
          selected = "",
          width    = "100%",
          options  = list(placeholder = "Search by organization name\u2026")
        ),
        tags$hr(style = "margin: 6px 0 16px 0; border-color: #e8edf2;"),
        
        # ── Filters now come first; the About box moved to the bottom ────
        tags$div(class = "infographic-section-title", role = "heading", `aria-level` = "2", "Filters"),
        uiOutput("map_result_count", role = "status", `aria-live` = "polite"),
        tags$p(class = "sidebar-section-label", "Partner Status"),
        radioButtons(
          "status_filter", label = tags$span(class = "visually-hidden", "Partner Status"),
          choices = c("All", "Active", "Lead"), selected = "All", inline = TRUE
        ),
        tags$hr(style = "margin: 14px 0; border-color: #e8edf2;"),
        checkboxInput(
          "recent_match_filter",
          label = paste0("Only show orgs with a match in the last 2 fiscal years (",
                         paste(recent_fys, collapse = " or "), ")"),
          value = FALSE
        ),
        tags$p(
          class = "filter-help", style = "margin-top:-4px;",
          "Fiscal years run July 1 \u2013 June 30 (e.g., FY26 = July 1, 2025 \u2013 June 30, 2026)."
        ),
        tags$hr(style = "margin: 14px 0; border-color: #e8edf2;"),
        tags$div(
          style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:5px;",
          tags$p(class = "sidebar-section-label", style = "margin:0;", "Community Priority"),
          actionLink("clear_filter", "Clear",
                     style = "font-size: 15px; color:#6b6b6b; text-decoration:none;")
        ),
        tags$p(
          style = "font-size: 15px; color:#6b6b6b; margin-bottom:8px; line-height:1.4;",
          "Hold Ctrl (Windows) or \u2318 Cmd (Mac) to select multiple."
        ),
        selectInput(
          "priority_filter", label = tags$span(class = "visually-hidden", "Community Priority"),
          choices   = names(group_map), selected = NULL,
          multiple  = TRUE, selectize = FALSE, size = 8, width = "100%"
        ),
        uiOutput("priority_selected_tags"),
        tags$hr(style = "margin: 14px 0; border-color: #e8edf2;"),
        
        # Shared note: the next three filters describe matches, not orgs.
        tags$div(
          class = "instruction-box", style = "margin-bottom:12px;",
          tags$strong("Note: "),
          "The Skill Area, Form of Engagement, and School / College / Unit filters apply to ",
          tags$em("matches"), " (projects between a community partner and U-M), not to the ",
          "organizations themselves. Selecting one shows organizations that have at least ",
          "one match with that attribute."
        ),
        tags$div(
          style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:5px;",
          tags$p(class = "sidebar-section-label", style = "margin:0;", "Skill Area"),
          if (length(skill_choices) > 0)
            actionLink("clear_skill_filter", "Clear",
                       style = "font-size: 15px; color:#6b6b6b; text-decoration:none;")
        ),
        tags$p(
          class = "filter-help",
          "The type of expertise a match called for (e.g., Data, Evaluation & Research)."
        ),
        if (length(skill_choices) > 0) {
          tagList(
            tags$p(
              style = "font-size: 15px; color:#6b6b6b; margin-bottom:8px; line-height:1.4;",
              "Hold Ctrl (Windows) or \u2318 Cmd (Mac) to select multiple."
            ),
            selectInput(
              "skill_filter", label = tags$span(class = "visually-hidden", "Skill Area"),
              choices = skill_choices, selected = NULL,
              multiple = TRUE, selectize = FALSE, size = 5, width = "100%"
            ),
            uiOutput("skill_selected_tags")
          )
        } else
          tags$p(style = "font-size: 15px;color:#6b6b6b;font-style:italic;", "No match data available yet."),
        tags$hr(style = "margin: 14px 0; border-color: #e8edf2;"),
        tags$div(
          style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:5px;",
          tags$p(class = "sidebar-section-label", style = "margin:0;", "Form of Engagement"),
          if (length(engagement_choices) > 0)
            actionLink("clear_engagement_filter", "Clear",
                       style = "font-size: 15px; color:#6b6b6b; text-decoration:none;")
        ),
        tags$p(
          class = "filter-help",
          "How U-M students, faculty, or staff worked with the partner (e.g., a course-based project or a volunteer opportunity)."
        ),
        if (length(engagement_choices) > 0) {
          tagList(
            tags$p(
              style = "font-size: 15px; color:#6b6b6b; margin-bottom:8px; line-height:1.4;",
              "Hold Ctrl (Windows) or \u2318 Cmd (Mac) to select multiple."
            ),
            selectInput(
              "engagement_filter", label = tags$span(class = "visually-hidden", "Form of Engagement"),
              choices = engagement_choices, selected = NULL,
              multiple = TRUE, selectize = FALSE, size = 5, width = "100%"
            ),
            uiOutput("engagement_selected_tags")
          )
        } else
          tags$p(style = "font-size: 15px;color:#6b6b6b;font-style:italic;", "No match data available yet."),
        tags$hr(style = "margin: 14px 0; border-color: #e8edf2;"),
        tags$div(
          style = "display:flex; justify-content:space-between; align-items:center; margin-bottom:5px;",
          tags$p(class = "sidebar-section-label", style = "margin:0;", "School / College / Unit"),
          if (length(scu_choices) > 0)
            actionLink("clear_scu_filter", "Clear",
                       style = "font-size: 15px; color:#6b6b6b; text-decoration:none;")
        ),
        if (length(scu_choices) > 0) {
          tagList(
            tags$p(
              style = "font-size: 15px; color:#6b6b6b; margin-bottom:8px; line-height:1.4;",
              "Hold Ctrl (Windows) or \u2318 Cmd (Mac) to select multiple."
            ),
            selectInput(
              "scu_filter", label = tags$span(class = "visually-hidden", "School, College, or Unit"),
              choices = scu_choices, selected = NULL,
              multiple = TRUE, selectize = FALSE, size = 5, width = "100%"
            ),
            uiOutput("scu_selected_tags")
          )
        } else
          tags$p(style = "font-size: 15px;color:#6b6b6b;font-style:italic;", "No match data available yet."),
        
        # ── Reopen the About popup ──────────────────────────────────────
        tags$hr(style = "margin: 18px 0; border-color: #e8edf2;"),
        actionLink("show_about", "\u2139\uFE0F About this map",
                   style = "font-size: 15px; font-weight:600; color:#00274C; text-decoration:none;")
      ),
      div(
        class = "html-fill-item html-fill-container",
        style = "position:relative; height:100%; display:flex; min-height:0;",
        card(
          class = "html-fill-item",
          full_screen = TRUE, style = "flex:1; min-width:0; min-height:0;",
          leafletOutput("map", height = "100%")
        ),
        tags$div(
          id    = "org-detail-drawer",
          class = "org-detail-drawer",
          role  = "region",
          `aria-label` = "Organization details",
          `aria-hidden` = "true",
          tabindex = "-1",
          uiOutput("org_side_panel")
        ),
        tags$div(
          class = "map-hint-pill",
          tags$span(`aria-hidden` = "true", "\U0001F4CD"), " Click a marker to see account details"
        )
      )
    )
  ),
  
  # ── No-geo-data tab ────────────────────────────────────────────────────────
  nav_panel(
    "Accounts with No Geographic Data",
    layout_sidebar(
      fillable = TRUE,
      sidebar = sidebar(
        bg      = "white",
        width   = 390,
        open    = list(desktop = "open", mobile = "closed"),
        padding = "16px",
        tags$p(class = "sidebar-section-label", style = "margin:0 0 4px 0;", "Has FY25/26 matches?"),
        radioButtons(
          "problem_match_filter", label = tags$span(class = "visually-hidden", "Has FY25 or FY26 matches"),
          choices = c("All", "Yes", "No"), selected = "All", inline = TRUE
        ),
        tags$hr(style = "margin: 14px 0; border-color: #e8edf2;"),
        uiOutput("problem_org_panel")
      ),
      card(
        full_screen = TRUE,
        card_header("Accounts with No Geographic Data"),
        card_body(
          tags$p(
            style = "font-size: 15px; color:#6b6b6b; margin-bottom:12px; line-height:1.45;",
            "These accounts don't have a physical address on file, so they can't be placed on the map. ",
            "Click on a row to see their details and matched projects."
          ),
          DTOutput("problem_table")
        )
      )
    )
  ),
  
  # ── Data Dictionary tab ───────────────────────────────────────────────────
  nav_panel(
    "Data Dictionary",
    div(
      style = "max-width:900px; margin:0 auto; padding:8px 4px 24px;",
      card(
        card_body(
          accordion(
            open = "Accounts Data",
            
            accordion_panel(
              "Accounts Data",
              tags$p(style = "font-size: 15px;color:#6b6b6b;margin-bottom:10px;",
                     "From ", tags$code("Accounts_wideCategories_Geocoded.csv"), ", one row per community partner."),
              field_table(list(
                c("Account Name", "The organization's official name."),
                c("Description", "Free-text summary of the org's programs and work, shown in the org detail panel."),
                c("Mission Statement", "Free-text summary of the org's mission statement, shown in the org detail panel if a description is not available."),
                c("Billing Address", "The org's primary mailing address on file."),
                c("Ginsberg Partner Status", "Where an organization is currently Active or a Lead."),
                c("Category 1\u20139", "Up to nine Community Priority tags per org, from the new accounts export's picklist. Already at the right granularity for map coloring/filtering, so each is used directly (see Community Priority Groups below) rather than rolled up further."),
                c("Website", "Joined in from a separate file, websites.csv, by account name."),
                c("Latitude / Longitude", "Geocoded coordinates. A few rows had missing/bad source addresses that geocoded to bogus points; those are either manually corrected or, if no address exists at all, excluded from the map and listed on the \u201cAccounts with No Geographic Data\u201d tab instead."),
                c("All-Time Matches", "Cumulative whole-number count of all matches per org over time, from Salesforce. This is different from the fiscal-year match counts shown on the Matches tab, which only cover the fiscal years in the matches data."),
                c("Created Date (\u201cPartner Since\u201d)", "Date the org was added to Salesforce, shown as just the year in the \u201cPartner Since\u201d field.")
              ))
            ),
            
            accordion_panel(
              "Matches Data",
              tags$p(style = "font-size: 15px;color:#6b6b6b;margin-bottom:10px;",
                     "From ", tags$code("Matches_Final.csv"), ", built by ", tags$code("data_processing.R"),
                     " from the FY25-26 matches export. One row per (Org, Project, FY, tag) - a
                     match with 2 Skill Areas and 1 Form of Engagement becomes 3 rows here."),
              field_table(list(
                c("Initiative: Initiative Name \u2192 Account Name \u2192 Org",
                  "Which community partner the match belongs to. The export itself only has combined \u201cOrgAbbrev: Project Title\u201d text, not a clean org field, so Account Name is resolved by joining each match's ID against the old tracking workbook's \u201cInitiative Account\u201d column, with a small manual override table and district-level fallbacks (e.g. a school match with no school-specific account falls back to the district) for the few that still don't resolve."),
                c("Initiative: Initiative Name \u2192 Project", "Name/title of the specific match or project (kept as-is, combined org+title text)."),
                c("Match: Match Name \u2192 Match Count", "Identifies each individual match. One project can contain several matches (e.g. many tutors under one literacy-tutoring initiative); every \u201cmatches\u201d number in the app counts individual matches, and match cards show how many matches sit under each project."),
                c("Skill Areas \u2192 Category", "The type of skill or expertise the match called for \u2014 already at the group level in this export (e.g. \u201cData, Evaluation & Research\u201d)."),
                c("Form of Engagement \u2192 Offering", "How U-M students, faculty, or staff worked with the partner (e.g. a course-based project, a volunteer opportunity). Powers the \u201cForm of Engagement\u201d filter."),
                c("Resource Offering \u2192 Resource.Offering", "The specific course, program, or semester the match ran under (e.g. \u201cFY25 Fall Rackham Intern Fellows\u201d). Shown as-is on each match card for context."),
                c("UM Connection \u2192 UM.Connection", "The U-M school, college, or unit involved in this match (including \u201cGinsberg-Sponsored Program\u201d for matches run through the Center's own programs). Powers the \u201cSchool/College/Unit\u201d filter and is shown on each match card \u2014 this is match-level, not an org-level attribute, since the same org can have matches through different units."),
                c("Match Completed Date \u2192 Completed", "When the match was marked complete."),
                c("Fiscal Year", "Derived from Completed. The fiscal year runs July 1 \u2013 June 30, so a date in Sept 2024 is FY25 (FY25 = July 1, 2024 \u2013 June 30, 2025).")
              ))
            ),
            
            accordion_panel(
              "Community Priority Groups",
              tags$p(style = "font-size: 15px;color:#6b6b6b;margin-bottom:10px;",
                     "The 15 values used for map coloring and the Community Priority filter, taken directly from
                     Category 1\u20139."),
              tags$ul(style = "font-size: 15px;color:#555;padding-left:18px;margin:0;",
                      lapply(names(group_map), tags$li))
            ),
            
            accordion_panel(
              "Skill Area Groups",
              tags$p(style = "font-size: 15px;color:#6b6b6b;margin-bottom:10px;",
                     "The 9 values used for the Skill Area filter, taken directly from Skill Area 1\u20133."),
              tags$ul(style = "font-size: 15px;color:#555;padding-left:18px;margin:0;",
                      lapply(names(skill_group_map), tags$li))
            ),
            
            accordion_panel(
              "Filters on the Map Tab",
              field_table(list(
                c("Partner Status", "Organization-level. Active / Lead / All."),
                c("Recent match (last 2 FYs)", "Toggle \u2014 shows only orgs with at least one match in the two most recent fiscal years found in the matches data (fiscal years run July 1 \u2013 June 30). Unchecked by default, so all community organizations are shown."),
                c("Community Priority", "Org-level. An org qualifies if any of its Category 1\u20139 tags matches a selected value."),
                c("Form of Engagement", "Match-level: filters matches, not organizations. An org qualifies if any of its matches has a selected engagement type."),
                c("Skill Area", "Match-level: filters matches, not organizations. An org qualifies if any of its matches has a selected skill area."),
                c("School / College / Unit", "Match-level, from UM Connection: filters matches, not organizations. An org qualifies if any of its matches involved a selected U-M school/college/unit.")
              ))
            ),
            
            accordion_panel(
              "Known Data Quality Notes",
              tags$ul(
                style = "font-size: 15px;color:#555;line-height:1.7;padding-left:20px;",
                tags$li(paste0(length(no_geo_names), " accounts have no address on file at all and can't be geocoded. They're excluded from the map and listed on the \u201cAccounts with No Geographic Data\u201d tab.")),
                tags$li("Two accounts (Detroit People's Platform; Next Chapter Bookclub of Saline) had bad source addresses that geocoded to another country. Both were manually corrected with verified addresses/coordinates."),
                tags$li("The Infographics tab's Southeast Michigan / Rest of Michigan split is a rough latitude/longitude bounding-box approximation, not actual county boundaries."),
                tags$li("All-Time Matches comes from Salesforce, while the match cards come from the FY25\u2013FY26 matches workbook, so an org's all-time number will usually be larger than the sum of its fiscal-year matches.")
              )
            )
          )
        )
      )
    )
  ),
  
  # ── Infographics tab ──────────────────────────────────────────────────────
  nav_panel(
    "Infographics",
    div(
      style = "max-width:1100px; margin:0 auto; padding:8px 4px 24px;",
      
      # ── Section 1: Community Partners at a Glance ──────────────────────
      card(
        card_body(
          tags$div(class = "infographic-section-title", role = "heading", `aria-level` = "2", "Community Partners at a Glance"),
          
          tags$div(
            class = "stat-tile-row",
            stat_tile(n_total, "Total Community Partners"),
            stat_tile(n_se_mi, "Southeast Michigan", geo_colors[["Southeast Michigan"]]),
            stat_tile(n_mi_total, "Total State of Michigan", geo_colors[["Rest of Michigan"]]),
            stat_tile(n_usa_other, "USA (Other States)", geo_colors[["USA (Other States)"]]),
            stat_tile(n_international, "International", geo_colors[["International"]])
          ),
          
          layout_columns(
            col_widths = c(6, 6),
            div(
              class = "chart-panel",
              tags$div(class = "chart-card-title", role = "heading", `aria-level` = "3", "Where Our Partners Are Located"),
              uiOutput("geo_donut")
            ),
            div(
              class = "chart-panel",
              tags$div(class = "chart-card-title", role = "heading", `aria-level` = "3", "Top 3 Community Priority Areas"),
              tags$p(
                style = "font-size: 15px;color:#6b6b6b;margin-top:-4px;margin-bottom:10px;",
                "By number of partners working in that area"
              ),
              uiOutput("top3_priority_bar")
            )
          )
        )
      ),
      
      tags$div(style = "height:20px;"),
      
      # ── Section 2: Matches Over Time ────────────────────────────────────
      card(
        card_body(
          tags$div(class = "infographic-section-title", role = "heading", `aria-level` = "2", "Matches Over Time"),
          tags$p(
            style = "font-size: 15px;color:#6b6b6b;margin-bottom:12px;",
            "Fiscal years run July 1 \u2013 June 30 (e.g., FY26 = July 1, 2025 \u2013 June 30, 2026)."
          ),
          
          div(
            class = "chart-panel",
            style = "margin-bottom:18px;",
            tags$div(class = "chart-card-title", role = "heading", `aria-level` = "3", leaderboard_title),
            uiOutput("leaderboard_bar")
          ),
          
          tags$div(
            class = "stat-tile-row",
            stat_tile(n_recent_matches,
                      paste0("Matches in the Last 2 FYs (", paste(recent_fys, collapse = " + "), ")")),
            div(
              class = "chart-panel", style = "flex:2 1 260px;",
              tags$div(class = "chart-card-title", role = "heading", `aria-level` = "3", "By Fiscal Year"),
              uiOutput("fy_comparison_bar")
            )
          ),
          
          tags$p(
            style = "font-size: 15px;color:#6b6b6b;margin-bottom:10px;",
            "Most common skill areas, forms of engagement, and community priorities among matches in the last 2 fiscal years:"
          ),
          layout_columns(
            col_widths = c(4, 4, 4),
            div(
              class = "chart-panel",
              tags$div(class = "chart-card-title", role = "heading", `aria-level` = "3", "Skill Areas"),
              uiOutput("skill_recent_bar")
            ),
            div(
              class = "chart-panel",
              tags$div(class = "chart-card-title", role = "heading", `aria-level` = "3", "Forms of Engagement"),
              uiOutput("engagement_recent_bar")
            ),
            div(
              class = "chart-panel",
              tags$div(class = "chart-card-title", role = "heading", `aria-level` = "3", "Community Priorities"),
              uiOutput("priority_recent_bar")
            )
          )
        )
      )
    )
  ),
  
  # ── About tab ─────────────────────────────────────────────────────────────
  nav_panel(
    "About",
    div(
      style = "max-width:800px; margin:0 auto; padding:8px 4px 24px;",
      card(
        card_body(
          tags$div(class = "infographic-section-title", role = "heading", `aria-level` = "2", "About This Map"),
          tags$p(
            style = "font-size: 15px;color:#444;line-height:1.65;margin-bottom:14px;",
            "This site visualizes the Edward Ginsberg Center's community partnerships. It displays where our ",
            "partners are located, what they focus on, and the matches we've facilitated between them ",
            "and University of Michigan students, faculty, and staff."
          ),
          div(class = "about-box",
              div(class = "about-title", "Where the Data Comes From"),
              tags$p("The Ginsberg Center began tracking community partner relationships in Salesforce in 2017.
                    The account data on this map comes from those Salesforce records, and the matches shown
                    come from the FY25 and FY26 match-tracking spreadsheet."),
              tags$p("Fiscal years run July 1 \u2013 June 30. For example, FY26 covers July 1, 2025 through
                    June 30, 2026."),
              tags$p("\u201cAll-Time Matches\u201d is the cumulative number of matches an organization has had
                    over time, from Salesforce. The match cards and fiscal-year counts shown for each
                    organization only cover the fiscal years in the match-tracking spreadsheet, so the
                    all-time number will usually be larger."),
              tags$p("This map is not a complete history of the Center's work, as relationships that predate
                    Salesforce, or that aren't fully reflected in how matches are recorded, may be under-
                    represented here. Treat this project as a current, evolving snapshot instead of a definitive record.")
          ),
          
          tags$div(class = "infographic-section-title", role = "heading", `aria-level` = "2", style = "margin-top:24px;", "Credits"),
          field_table(list(
            c("Built by:", "\u201cGinsberg Center Data & Evaluation Team\u201d"),
            c("Data sources:", "Salesforce account records; the FY25\u2013FY26 match-tracking workbook (\u201cMatches (for GC Map).xlsx\u201d)"),
            c("Categorization:", "Community Priority and Skill Area groupings developed in partnership with Ginsberg Center staff (see Data Dictionary tab)"),
            c("Design:", "Built to the Ginsberg Center / University of Michigan brand style guide"),
            c("Built with:", "R, Shiny, leaflet, bslib, and DT"),
            c("Questions or corrections?", "[Placeholder \u2014 add a contact email or feedback link.]")
          ))
        )
      )
    )
  )
)

# ── Server ────────────────────────────────────────────────────────────────────

server <- function(input, output, session) {
  # Show the About popup as soon as the page loads; closing it reveals the map.
  showModal(about_modal())
  observeEvent(input$show_about, showModal(about_modal()))
  
  # Logo click: switch to the Map tab, close any open org panel, reset the view.
  observeEvent(input$go_home, {
    nav_select("main_nav", "Map")
    selected_org(NULL)
    leafletProxy("map") |>
      clearGroup("highlight") |>
      clearPopups() |>
      setView(lng = -83.5, lat = 42.4, zoom = 9)
  })
  
  # Logo Output
  # Does an org match any selected focus area group?
  org_matches <- function(org_row, selected_groups) {
    selected_cats <- unlist(group_map[selected_groups], use.names = FALSE)
    org_cats      <- unlist(org_row[, cat_cols], use.names = FALSE)
    org_cats      <- org_cats[!is.na(org_cats) & org_cats != ""]
    any(org_cats %in% selected_cats)
  }
  
  # ── Initial map render ────────────────────────────────────────────────────
  output$map <- renderLeaflet({
    leaflet(map_orgs) |>
      addProviderTiles("OpenStreetMap") |>
      setView(lng = -83.5, lat = 42.4, zoom = 9) |>
      addCircleMarkers(
        lng          = ~longitude,
        lat          = ~latitude,
        layerId      = ~Account.Name,
        label        = make_label(map_orgs),
        labelOptions = labelOptions(textsize = "13px"),
        group        = "all",
        radius       = 9,
        color        = "#ffffff",
        fillColor    = marker_color,
        fillOpacity  = 0.95,
        weight       = 2,
        opacity      = 1,
        clusterOptions = markerClusterOptions()
      ) |>
      addEasyButton(easyButton(
        icon    = "fa-crosshairs",
        title   = "Reset view",
        onClick = JS("function(btn, map){ map.setView([42.4, -83.5], 9); }")
      ))
  })
  
  # ── Live result count, shown at the top of the Filters section ───────────
  result_count <- reactiveVal(nrow(map_orgs))
  visible_orgs <- reactiveVal(map_orgs$Account.Name)
  
  output$map_result_count <- renderUI({
    n <- result_count()
    pill <- if (n == 0) {
      tags$div(
        class = "result-count-pill result-count-zero",
        "\u26A0\uFE0F No accounts match these filters"
      )
    } else {
      tags$div(
        class = "result-count-pill",
        tags$strong(format(n, big.mark = ",")), "results."
      )
    }
    tagList(
      pill,
      tags$div(
        style = "margin-top:-8px; margin-bottom:14px;",
        actionLink("clear_all_filters", "Clear all filters",
                   style = "font-size: 15px; color:#6b6b6b; text-decoration:none;")
      )
    )
  })
  
  # ── Selected-value chips (so a selection doesn't visually disappear once
  #    you scroll to a different filter or click into another listbox) ────
  output$priority_selected_tags <- renderUI({
    selected_tags_ui(input$priority_filter, colors = group_colors)
  })
  output$skill_selected_tags <- renderUI({
    selected_tags_ui(input$skill_filter)
  })
  output$engagement_selected_tags <- renderUI({
    selected_tags_ui(input$engagement_filter)
  })
  output$scu_selected_tags <- renderUI({
    selected_tags_ui(input$scu_filter)
  })
  
  # ── Re-render markers when filters change ─────────────────────────────────
  observe({
    selected   <- input$priority_filter
    status     <- input$status_filter
    recent_only <- input$recent_match_filter
    engagement <- input$engagement_filter
    skill      <- input$skill_filter
    scu        <- input$scu_filter
    
    base <- if (is.null(status) || status == "All") map_orgs
    else map_orgs |> filter(Ginsberg.Partner.Status == status)
    
    if (isTRUE(recent_only)) {
      recent_orgs <- projects |> filter(FY %in% recent_fys) |> pull(Org) |> unique()
      base        <- base |> filter(Account.Name %in% recent_orgs)
    }
    
    if (!is.null(engagement) && length(engagement) > 0) {
      eng_orgs <- projects |> filter(Offering %in% engagement) |> pull(Org) |> unique()
      base     <- base |> filter(Account.Name %in% eng_orgs)
    }
    
    if (!is.null(skill) && length(skill) > 0) {
      skill_orgs <- projects |> filter(skill_to_group[Category] %in% skill) |> pull(Org) |> unique()
      base       <- base |> filter(Account.Name %in% skill_orgs)
    }
    
    if (!is.null(scu) && length(scu) > 0) {
      scu_orgs <- projects |> filter(UM.Connection %in% scu) |> pull(Org) |> unique()
      base     <- base |> filter(Account.Name %in% scu_orgs)
    }
    
    # Remember which orgs are on the map right now, so the search box can
    # tell whether a searched org is hidden by the current filters.
    visible_orgs(base$Account.Name)
    
    leafletProxy("map") |>
      clearMarkers() |>
      clearMarkerClusters() |>
      clearGroup("highlight") |>
      clearPopups()
    
    # Nothing to plot - stop here. (Without this guard, sapply() over a
    # zero-row data frame below returns list() instead of logical(0), and
    # indexing a data frame with list() throws an error - that was the
    # source of the crash when a filter combination matched nothing.)
    if (nrow(base) == 0) {
      result_count(0)
      return(invisible(NULL))
    }
    
    if (length(selected) == 0) {
      result_count(nrow(base))
      leafletProxy("map") |>
        addCircleMarkers(
          data         = base,
          lng          = ~longitude,
          lat          = ~latitude,
          layerId      = ~Account.Name,
          label        = make_label(base),
          labelOptions = labelOptions(textsize = "13px"),
          group        = "all",
          radius       = 9,
          color        = "#ffffff",
          fillColor    = marker_color,
          fillOpacity  = 0.95,
          weight       = 2,
          opacity      = 1,
          clusterOptions = markerClusterOptions()
        )
    } else {
      matched   <- base[sapply(seq_len(nrow(base)), function(i) org_matches(base[i, ], selected)), ]
      unmatched <- base[sapply(seq_len(nrow(base)), function(i) !org_matches(base[i, ], selected)), ]
      result_count(nrow(matched))
      
      if (nrow(unmatched) > 0) {
        leafletProxy("map") |>
          addCircleMarkers(
            data         = unmatched,
            lng          = ~longitude,
            lat          = ~latitude,
            layerId      = ~Account.Name,
            label        = make_label(unmatched),
            labelOptions = labelOptions(textsize = "13px"),
            radius       = 5,
            color        = "#bbbbbb",
            fillColor    = "#cccccc",
            fillOpacity  = 0.3,
            weight       = 1,
            opacity      = 0.4,
            group        = "unmatched"
          )
      }
      if (nrow(matched) > 0) {
        leafletProxy("map") |>
          addCircleMarkers(
            data         = matched,
            lng          = ~longitude,
            lat          = ~latitude,
            layerId      = ~Account.Name,
            label        = make_label(matched),
            labelOptions = labelOptions(textsize = "13px"),
            radius       = 10,
            color        = "#ffffff",
            fillColor    = marker_color,
            fillOpacity  = 0.95,
            weight       = 2.5,
            opacity      = 1,
            group        = "matched"
          )
      }
    }
  })
  
  # ── Clear community priority filter ───────────────────────────────────────
  observeEvent(input$clear_filter, {
    updateSelectInput(session, "priority_filter", selected = character(0))
  })
  
  # ── Clear form of engagement filter ───────────────────────────────────────
  observeEvent(input$clear_engagement_filter, {
    updateSelectInput(session, "engagement_filter", selected = character(0))
  })
  
  # ── Clear skill area filter ───────────────────────────────────────────────
  observeEvent(input$clear_skill_filter, {
    updateSelectInput(session, "skill_filter", selected = character(0))
  })
  
  # ── Clear school/college/unit filter ──────────────────────────────────────
  observeEvent(input$clear_scu_filter, {
    updateSelectInput(session, "scu_filter", selected = character(0))
  })
  
  # ── Clear every filter on the Map tab, back to its default state ──────────
  observeEvent(input$clear_all_filters, {
    updateRadioButtons(session, "status_filter", selected = "All")
    updateCheckboxInput(session, "recent_match_filter", value = FALSE)
    updateSelectInput(session, "priority_filter", selected = character(0))
    updateSelectInput(session, "skill_filter", selected = character(0))
    updateSelectInput(session, "engagement_filter", selected = character(0))
    updateSelectInput(session, "scu_filter", selected = character(0))
  })
  
  # ── Selected org state ────────────────────────────────────────────────────
  selected_org <- reactiveVal(NULL)
  
  observeEvent(input$deselect_org, {
    selected_org(NULL)
    leafletProxy("map") |> clearGroup("highlight") |> clearPopups()
  })
  
  # ── Marker click: highlight + popup + sidebar ─────────────────────────────
  observeEvent(input$map_marker_click, {
    click <- input$map_marker_click
    if (!is.null(click$id)) {
      selected_org(click$id)
      org <- map_orgs |> filter(Account.Name == click$id)
      if (nrow(org) > 0) {
        leafletProxy("map") |>
          clearGroup("highlight") |>
          clearPopups() |>
          addCircleMarkers(
            lng         = click$lng,
            lat         = click$lat,
            radius      = 16,
            color       = "#FFD700",
            fillOpacity = 0,
            weight      = 3,
            opacity     = 1,
            group       = "highlight",
            options     = pathOptions(interactive = FALSE)
          ) |>
          addPopups(
            lng   = click$lng,
            lat   = click$lat,
            popup = make_popup(org)
          )
      }
    }
  })
  
  # ── Organization search: fly to the org, highlight it, open its panel ────
  observeEvent(input$org_search, {
    nm <- input$org_search
    if (is.null(nm) || !nzchar(nm)) return(invisible(NULL))
    
    org <- map_orgs |> filter(Account.Name == nm)
    if (nrow(org) == 0) return(invisible(NULL))
    
    # The org exists but the current filters are hiding it from the map.
    if (!(nm %in% visible_orgs())) {
      showNotification(
        paste0(nm, " is hidden by the current filters. Click \u201cClear all filters\u201d to see it."),
        type = "warning", duration = 8
      )
      updateSelectizeInput(session, "org_search", selected = "")
      return(invisible(NULL))
    }
    
    lng <- org$longitude[1]
    lat <- org$latitude[1]
    
    selected_org(nm)
    leafletProxy("map") |>
      clearGroup("highlight") |>
      clearPopups() |>
      setView(lng = lng, lat = lat, zoom = 15) |>
      addCircleMarkers(
        lng         = lng,
        lat         = lat,
        radius      = 16,
        color       = "#FFD700",
        fillOpacity = 0,
        weight      = 3,
        opacity     = 1,
        group       = "highlight",
        options     = pathOptions(interactive = FALSE)
      )
    
    # Clear the box so the same org can be searched for again later.
    updateSelectizeInput(session, "org_search", selected = "")
  }, ignoreInit = TRUE)
  
  # Clicking blank map clears highlight and popup only
  # (do NOT reset selected_org — marker clicks propagate to map_click too)
  observeEvent(input$map_click, {
    leafletProxy("map") |> clearGroup("highlight") |> clearPopups()
  })
  
  # ── Shared org detail builder (Details/Matches tabs) ─────────────────────
  # Used by both the Map tab's sidebar and the "No Geographic Data" tab's
  # sidebar, so the two stay visually and behaviorally consistent.
  build_org_detail_ui <- function(org_name, data, deselect_id) {
    org <- data |> filter(Account.Name == org_name)
    if (nrow(org) == 0) return(NULL)
    
    grp     <- org$primary_group
    grp_col <- if (!is.na(grp)) group_pal(grp) else "#cccccc"
    
    org_projects <- projects_agg |> filter(Org == org_name) |> arrange(FY, Project)
    
    has_zip <- !is.na(org$Billing.Zip.Postal.Code) && org$Billing.Zip.Postal.Code != ""
    addr_parts <- c(
      org$Billing.Address.Line.1,
      if (!is.na(org$Billing.Address.Line.2) && org$Billing.Address.Line.2 != "NA")
        org$Billing.Address.Line.2,
      paste0(org$Billing.City, ", ", org$Billing.State.Province,
             if (has_zip) paste0(" ", org$Billing.Zip.Postal.Code))
    )
    addr <- paste(addr_parts[addr_parts != "" & !is.na(addr_parts)], collapse = "\n")
    
    # One match card, built from one row of org_projects.
    make_match_card <- function(p) {
      fy_bg  <- if (isTRUE(p$FY == "FY25")) "#4e79a7" else "#FFCB05"
      fy_txt <- if (isTRUE(p$FY == "FY25")) "#fff"    else "#1a1a1a"
      tags$div(
        class = paste("match-card", tolower(p$FY)),
        # Top row: FY badge + date
        tags$div(
          style = "display:flex; justify-content:space-between; align-items:flex-start; margin-bottom:6px;",
          tags$span(
            style = paste0("background:", fy_bg, ";color:", fy_txt,
                           ";padding:2px 9px;border-radius:20px;font-size: 15px;font-weight:700;"),
            if (is.na(p$FY)) "No date" else p$FY
          ),
          if (!is.na(p$Completed))
            tags$span(
              style = "font-size: 15px; color:#6b6b6b; white-space:nowrap; margin-left:4px;",
              paste0("Completed: ", format(p$Completed, "%b %d, %Y"))
            )
        ),
        # Project title
        tags$p(
          style = "font-size: 15px; font-weight:600; color:#1a1a1a; margin:0 0 5px 0;",
          p$Project
        ),
        if (p$Match.Count > 1)
          tags$p(
            style = "font-size: 15px; color:#666; margin:0 0 4px 0;",
            tags$strong(style = "color:#00274C;", "Matches under this project: "), p$Match.Count
          ),
        # Resource Offering: the course/program/semester this match ran
        # under (e.g. "FY25 Fall Rackham Intern Fellows"), for context.
        if (!is.na(p$Resource.Offering))
          tags$p(
            style = "font-size: 15px; color:#666; margin:0 0 2px 0;",
            tags$strong(style = "color:#00274C;", "Resource Offering: "), p$Resource.Offering
          ),
        # Aggregated skill areas + form of engagement for this match
        if (!is.na(p$Skill.Areas))
          tags$p(
            style = "font-size: 15px; color:#666; margin:0 0 2px 0;",
            tags$strong(style = "color:#00274C;", "Skill Areas: "), p$Skill.Areas
          ),
        if (!is.na(p$Forms.of.Engagement))
          tags$p(
            style = "font-size: 15px; color:#666; margin:0 0 2px 0;",
            tags$strong(style = "color:#00274C;", "Form of Engagement: "), p$Forms.of.Engagement
          ),
        # School/College/Unit: the U-M school, college, or unit involved
        # in this match, from the matches data's UM Connection column.
        if (!is.na(p$UM.Connection))
          tags$p(
            style = "font-size: 15px; color:#666; margin:0;",
            tags$strong(style = "color:#00274C;", "School/College/Unit: "), p$UM.Connection
          )
      )
    }
    
    # Build match cards - one per actual match (see projects_agg above),
    # not one per skill-area tag that match happened to carry. Cards are
    # grouped under a header per fiscal year that states that year's count,
    # so these numbers can't be mistaken for the org's All-Time Matches.
    if (nrow(org_projects) == 0) {
      proj_html <- tags$p(
        style = "color:#6b6b6b; font-style:italic; font-size: 15px;",
        "No matched projects on record."
      )
    } else {
      fy_key    <- ifelse(is.na(org_projects$FY), "No completion date", org_projects$FY)
      fy_groups <- split(seq_len(nrow(org_projects)), fy_key)
      proj_html <- tagList(
        tags$p(
          style = "font-size: 15px; color:#6b6b6b; margin:0 0 8px 0; line-height:1.4;",
          "Matches by fiscal year (July 1 \u2013 June 30). These counts cover only the fiscal years in the match-tracking data, not the all-time total."
        ),
        lapply(names(fy_groups), function(fy) {
          idx <- fy_groups[[fy]]
          tagList(
            tags$p(
              style = "font-size: 15px; font-weight:700; color:#00274C; margin:10px 0 6px 0;",
              paste0(fy, ": ", sum(org_projects$Match.Count[idx]), " match",
                     if (sum(org_projects$Match.Count[idx]) != 1) "es" else "")
            ),
            lapply(idx, function(i) make_match_card(org_projects[i, ]))
          )
        })
      )
    }
    
    tagList(
      # ── Org header: group color accent stripe ────────────────────────────
      tags$div(
        style = paste0(
          "border-left:4px solid ", grp_col, "; padding-left:10px; margin-bottom:10px;"
        ),
        tags$div(class = "org-name", org_name),
        if (!is.na(org$Website) && org$Website != "")
          tags$a(class = "org-website", href = org$Website,
                 target = "_blank", rel = "noopener noreferrer", org$Website,
                 tags$span(class = "visually-hidden", " (opens in a new tab)")),
        if (!is.na(org$Ginsberg.Partner.Status) && org$Ginsberg.Partner.Status != "")
          tags$span(
            style = paste0(
              "display:inline-block;padding:2px 10px;border-radius:20px;",
              "font-size: 15px;font-weight:700;",
              if (org$Ginsberg.Partner.Status == "Active")
                "background:#198754;color:#fff;"
              else
                "background:#FFCB05;color:#1a1a1a;"
            ),
            org$Ginsberg.Partner.Status
          )
      ),
      
      # ── Stats: all-time matches + partnership length ─────────────────────
      tags$div(
        style = "display:flex; gap:22px; margin-bottom:14px;",
        tags$div(
          tags$p(
            style = "font-size: 15px;font-weight:700;text-transform:uppercase;letter-spacing:0.09em;color:#00274C;margin-bottom:3px;",
            "All-Time Matches"
          ),
          if (!is.na(org$Total.Matches))
            tags$p(style = "font-size: 16px;font-weight:700;color:#1a1a1a;margin:0;", org$Total.Matches)
          else
            tags$p(style = "font-size: 15px;font-weight:500;color:#6b6b6b;font-style:italic;margin:0;", "Coming soon")
        ),
        tags$div(
          tags$p(
            style = "font-size: 15px;font-weight:700;text-transform:uppercase;letter-spacing:0.09em;color:#00274C;margin-bottom:3px;",
            "Partner Since"
          ),
          if (!is.na(org$Created.Date))
            tags$p(style = "font-size: 15px;font-weight:700;color:#1a1a1a;margin:0;", format_partner_since(org$Created.Date))
          else
            tags$p(style = "font-size: 15px;font-weight:500;color:#6b6b6b;font-style:italic;margin:0;", "Coming soon")
        )
      ),
      
      # ── Details / Matches tabs ───────────────────────────────────────────
      navset_tab(
        nav_panel(
          "Details",
          tags$div(
            style = "padding-top:10px;",
            # Address
            if (!is.na(org$Billing.Address.Line.1) && org$Billing.Address.Line.1 != "")
              tags$p(
                style = "font-size: 15px;color:#666;white-space:pre-line;margin-bottom:12px;",
                addr
              ),
            # Focus area badges
            if (!is.na(org$Categories)) {
              cat_vals <- unlist(org[, cat_cols], use.names = FALSE)
              cat_vals <- cat_vals[!is.na(cat_vals) & cat_vals != ""]
              tags$div(
                style = "margin-bottom:14px;",
                tags$p(
                  style = "font-size: 15px;font-weight:700;text-transform:uppercase;letter-spacing:0.09em;color:#00274C;margin-bottom:7px;",
                  "Focus Areas"
                ),
                tagList(lapply(cat_vals, function(cat) {
                  bg <- group_pal(cat_to_group[cat])
                  tags$span(
                    style = paste0(
                      "background:", bg, ";color:", text_on(bg), ";",
                      "padding:3px 10px;border-radius:20px;",
                      "font-size: 15px;font-weight:500;",
                      "margin:2px;display:inline-block;"
                    ),
                    cat
                  )
                }))
              )
            },
            # About: prefer Description, fall back to Mission Statement
            # when there's no description on file for this org.
            {
              about_text <- if (!is.na(org$Description) && org$Description != "")
                org$Description
              else if (!is.na(org$Mission.Statement) && org$Mission.Statement != "")
                org$Mission.Statement
              else
                NA_character_
              
              if (!is.na(about_text))
                tags$div(
                  tags$p(
                    style = "font-size: 15px;font-weight:700;text-transform:uppercase;letter-spacing:0.09em;color:#00274C;margin-bottom:5px;",
                    "About"
                  ),
                  tags$p(
                    style = "font-size: 15px;color:#555;line-height:1.55;margin:0;",
                    about_text
                  )
                )
            }
          )
        ),
        nav_panel(
          paste("Matches by Fiscal Year", if (nrow(org_projects) > 0) paste0("(", sum(org_projects$Match.Count), ")")),
          tags$div(style = "padding-top:10px;", proj_html)
        )
      ),
      
      # ── Close button, sits under the tabs content (not floating) ────────
      tags$div(
        style = "margin-top:16px; padding-top:14px; border-top:1px solid #eef1f5;",
        actionLink(deselect_id, "\u00D7 Close", class = "close-panel-btn")
      )
    )
  }
  
  # ── Map tab: right-hand detail drawer ────────────────────────────────────
  # Overlays the map's right edge only when an account is selected, rather
  # than permanently reserving column width the way the old left-sidebar
  # panel did - the map stays full width until something is clicked.
  output$org_side_panel <- renderUI({
    org_name <- selected_org()
    if (is.null(org_name)) return(NULL)
    build_org_detail_ui(org_name, map_orgs, "deselect_org")
  })
  
  # Toggle the drawer's open/closed CSS class whenever the selection
  # changes, rather than inserting/removing the container itself - that's
  # what lets the slide-in/out transition actually play both ways.
  observe({
    session$sendCustomMessage("toggleOrgDrawer", !is.null(selected_org()))
  })
  
  # ── No-geo-data tab: table + detail panel ────────────────────────────────
  selected_problem_org <- reactiveVal(NULL)
  
  # The table render and the row-selection handler both need to agree on
  # exactly which rows are showing - row_selected gives a position within
  # whatever's currently rendered, not within the full problem_orgs, so
  # both read from this one reactive instead of each filtering separately
  # (which is what let them drift out of sync and select the wrong org).
  filtered_problem_orgs <- reactive({
    filtered <- problem_orgs
    if (!is.null(input$problem_match_filter) && input$problem_match_filter != "All") {
      filtered <- filtered |>
        filter(has_recent_match == (input$problem_match_filter == "Yes"))
    }
    filtered
  })
  
  output$problem_table <- renderDT({
    datatable(
      filtered_problem_orgs() |>
        transmute(
          `Account Name`   = Account.Name,
          `Partner Status` = ifelse(is.na(Ginsberg.Partner.Status) | Ginsberg.Partner.Status == "",
                                    "\u2014", Ginsberg.Partner.Status),
          `Focus Areas`    = ifelse(is.na(Categories), "\u2014", Categories)
        ),
      selection = "single",
      rownames  = FALSE,
      options   = list(pageLength = 25, dom = "ftip"),
      class     = "display"
    )
  })
  
  observeEvent(input$problem_table_rows_selected, {
    sel <- input$problem_table_rows_selected
    if (length(sel) == 0) {
      selected_problem_org(NULL)
    } else {
      selected_problem_org(filtered_problem_orgs()$Account.Name[sel])
    }
  })
  
  observeEvent(input$deselect_problem_org, {
    selected_problem_org(NULL)
    dataTableProxy("problem_table") |> selectRows(NULL)
  })
  
  output$problem_org_panel <- renderUI({
    org_name <- selected_problem_org()
    
    if (is.null(org_name)) {
      return(div(class = "instruction-box",
                 tags$strong("Click an account"), " in the table to view its details and matched projects."
      ))
    }
    
    build_org_detail_ui(org_name, problem_orgs, "deselect_problem_org")
  })
  
  # ── Infographics charts ──────────────────────────────────────────────────
  # All static/non-reactive - the underlying data doesn't depend on any
  # filter or selection, so these just render once per session.
  
  output$geo_donut <- renderUI({
    html_donut(
      geo_counts |> filter(Geo.Bucket != "Unknown"),
      label_col = "Geo.Bucket", val_col = "n", colors = geo_colors
    )
  })
  
  output$top3_priority_bar <- renderUI({
    html_hbar(top3_priorities_df, "Priority", "n", colors = group_colors, unit_label = "partner")
  })
  
  output$leaderboard_bar <- renderUI({
    html_hbar(matches_leaderboard, "Org", "Matches", colors = "#00274C", unit_label = "match")
  })
  
  output$fy_comparison_bar <- renderUI({
    html_hbar(
      recent_by_fy, "FY", "n",
      colors = bar_colors_for(nrow(recent_by_fy)), unit_label = "match"
    )
  })
  
  output$skill_recent_bar <- renderUI({
    html_hbar(top_skills_recent, "Skill.Areas", "n",
              colors = bar_colors_for(nrow(top_skills_recent)), unit_label = "match")
  })
  
  output$engagement_recent_bar <- renderUI({
    html_hbar(top_engagement_recent, "Forms.of.Engagement", "n",
              colors = bar_colors_for(nrow(top_engagement_recent)), unit_label = "match")
  })
  
  output$priority_recent_bar <- renderUI({
    html_hbar(top_priorities_recent, "primary_group", "n",
              colors = group_colors, unit_label = "match")
  })
}

shinyApp(ui = ui, server = server)