# check_infographics

# Run from the app folder in the R console (not "Run App"):
#   source("check_infographics.R")
# It loads app.R's data objects (does not launch the app) and prints checks.

suppressMessages(source("app.R"))
hr <- function(x) cat("\n====", x, "====\n")

hr("Accounts")
cat("rows:", nrow(orgs), "| unique names:", n_distinct(orgs$Account.Name), "\n")
if (anyDuplicated(orgs$Account.Name))
  print(orgs$Account.Name[duplicated(orgs$Account.Name)])   # duplicates inflate every count

hr("Geo buckets (tiles + donut)")
print(table(orgs$Geo.Bucket, useNA = "ifany"))
cat("\nOrgs bucketed International - confirm these really are outside the US:\n")
print(orgs |> filter(Geo.Bucket == "International") |>
        select(Account.Name, Billing.State.Province, latitude, longitude))
cat("\nOrgs bucketed Michigan but with no coordinates:\n")
print(orgs |> filter(Geo.Bucket %in% c("Southeast Michigan", "Rest of Michigan"),
                     is.na(latitude) | is.na(longitude)) |> select(Account.Name))
cat("\nAccounts in no_geo_names that DO have coordinates (corrected but still hidden):\n")
print(orgs |> filter(Account.Name %in% no_geo_names, !is.na(latitude)) |>
        select(Account.Name, latitude, longitude))

hr("Community priorities")
cat("orgs with no recognized Community Priority:",
    sum(lengths(org_priority_groups) == 0), "\n")
print(top3_priorities_df)

hr("Matches")
raw <- read.csv("Matches_Final.csv", check.names = FALSE)
cat("raw match rows:", nrow(raw), "| aggregated matches:", nrow(projects_agg),
    "(raw > aggregated means same-named projects were merged)\n")
print(table(projects_agg$FY, useNA = "ifany"))
cat("\nMatches with no Org:", sum(is.na(projects_agg$Org) | projects_agg$Org == ""), "\n")
cat("Match orgs not found in accounts file (priority chart drops these):\n")
print(setdiff(unique(projects_agg$Org), orgs$Account.Name))
cat("\nSkill tags not in skill_group_map (silently dropped):\n")
print(setdiff(na.omit(unique(projects$Category)), names(skill_group_map)))
cat("\nForm of Engagement values containing ';' (would be split wrongly):\n")
print(grep(";", engagement_choices, value = TRUE))

hr("Recent-FY charts")
cat("recent_fys:", paste(recent_fys, collapse = ", "), "| n_recent_matches:", n_recent_matches, "\n")
cat("matches counted in priority chart:", sum(top_priorities_recent$n),
    "of", n_recent_matches, "\n")
print(recent_by_fy)

hr("Leaderboard")
cat("all-time source (Total.Matches) in use:", leaderboard_is_alltime, "\n")
print(matches_leaderboard)


# Why are there 369 raw match rows but only 290 aggregated matches?
# Run in the app folder:  source("check_match_counts.R")
suppressMessages(source("app.R"))

raw <- read.csv("Matches_Final.csv", check.names = FALSE)
cat("columns:\n"); print(names(raw))

skill_cols <- c("Skill Area 1", "Skill Area 2", "Skill Area 3")
eng_cols   <- paste("Form of Engagement", 1:4)
blank <- function(x) is.na(x) | trimws(as.character(x)) == ""

# 1) rows with no skill area AND no form of engagement vanish entirely
no_tags <- apply(raw[, c(skill_cols, eng_cols)], 1, function(r) all(blank(r)))
cat("\nRows with no Skill Area and no Form of Engagement (dropped):", sum(no_tags), "\n")

# 2) rows sharing the same org + project name + fiscal year get merged
d <- raw |>
  mutate(FY = fy_label(parse_flexible_date(`Match Completed Date`))) |>
  count(`Account Name`, `Initiative: Initiative Name`, FY, name = "rows") |>
  filter(rows > 1) |> arrange(desc(rows))
cat("\nOrg + project + FY combos that appear on more than one row:", nrow(d),
    "(covering", sum(d$rows) - nrow(d), "extra rows)\n")
print(head(d, 15))

# 3) rows with no completion date get no fiscal year
cat("\nRows with no Match Completed Date:", sum(blank(raw$`Match Completed Date`)), "\n")
