# Author: Mark Richardson and Claude Code
# Purpose: Verify the SI claims in the User Guide, Coverage: Personnel Actions.
#   (1) SL in FWD, less FedScope's deaths (SK) and other separations (SL),
#       equals FedScope's SI count in every quarter from 2014 Q4 to 2017 Q2.
#   (2) In 2015 FedScope reports 10,414 SI separations and the FOIA data 1,086.
#   Run from the repository root. fs_sep_hive holds FedScope's downloadable
#   files and is not in the repository.

library(arrow)
library(dplyr)

# FedScope SI counts, exported 2022-10-10. Row 1 is the header, row 2 the
# quarter labels, row 3 the counts. Fiscal-year total columns drop out in the
# join below because their labels match no quarter.
# The export's last line is malformed, so read.delim() gives two warnings
# (embedded nulls, incomplete final line). They do not affect rows 1 to 3.
si_raw <- read.delim(
  "metadata/validation/fedscope_si/si_totals_fy_2015_2019_10-10-2022.csv",
  header = FALSE, fileEncoding = "UTF-16", colClasses = "character"
)
si <- tibble(label = unlist(si_raw[2, ]), fedscope_si = unlist(si_raw[3, ]))

# FWD: all SL separations by month
fwd <- open_dataset("sep_hive", unify_schemas = TRUE) |>
  filter(year >= 2014, year <= 2017, separation_category_code == "SL") |>
  count(year, month, name = "fwd_sl") |>
  collect()

# FedScope: deaths and other separations by month
fs <- open_dataset("../final_production/fed_scope/fs_sep_hive") |>
  filter(SEP %in% c("SK", "SL")) |>
  count(EFDATE, name = "fs_sk_sl") |>
  collect() |>
  mutate(
    year = as.integer(substr(EFDATE, 1, 4)),
    month = as.integer(substr(EFDATE, 5, 6))
  )

# Net the two, sum to quarters, and compare with the SI counts
check <- inner_join(fwd, fs, by = c("year" = "year", "month" = "month")) |>
  mutate(quarter = ceiling(month / 3)) |>
  group_by(year, quarter) |>
  summarize(fwd_net = sum(fwd_sl) - sum(fs_sk_sl), .groups = "drop") |>
  mutate(label = paste(
    c("JAN-MAR", "APR-JUN", "JUL-SEP", "OCT-DEC")[quarter],
    year
  )) |>
  inner_join(si, by = c("label" = "label")) |>
  mutate(
    fedscope_si = as.integer(fedscope_si),
    diff = fwd_net - fedscope_si
  ) |>
  filter(year < 2017 | quarter <= 2)

print(check)
stopifnot(nrow(check) == 11, all(check$diff == 0))

# 2015 totals: FedScope and FOIA
foia_si <- open_dataset("buzz_feed/bz_sep_hive_raw", unify_schemas = TRUE) |>
  filter(year == 2015, sep_code == "SI") |>
  nrow()
stopifnot(sum(check$fedscope_si[check$year == 2015]) == 10414, foia_si == 1086)
