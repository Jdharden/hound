# Rebuilds the package datasets. Run from the package root:
#   Rscript data-raw/build_data.R

# CPI-U annual averages ------------------------------------------------------
# Source: https://github.com/datasets/cpi-us (mirror of BLS series CUUR0000SA0)
raw <- read.csv("data-raw/cpiai.csv", stringsAsFactors = FALSE)
raw$year <- as.integer(substr(raw$Date, 1, 4))
cpi_u <- aggregate(Index ~ year, raw, function(v) c(cpi = round(mean(v), 3), months = length(v)))
cpi_u <- data.frame(year = cpi_u$year, cpi = cpi_u$Index[, "cpi"],
                    months = as.integer(cpi_u$Index[, "months"]))
# Keep years through 2025. October 2025 was never collected (shutdown), so
# 2025 is an 11-month average; drop the partial current year.
cpi_u <- tibble::as_tibble(cpi_u[cpi_u$year <= 2025, ])
stopifnot(abs(cpi_u$cpi[cpi_u$year == 2020] - 258.811) < 0.001)

# State names, postal codes, AP abbreviations and FIPS codes -------------------
state_info <- tibble::tribble(
  ~name, ~postal, ~ap, ~fips,
  "Alabama", "AL", "Ala.", "01",
  "Alaska", "AK", "Alaska", "02",
  "Arizona", "AZ", "Ariz.", "04",
  "Arkansas", "AR", "Ark.", "05",
  "California", "CA", "Calif.", "06",
  "Colorado", "CO", "Colo.", "08",
  "Connecticut", "CT", "Conn.", "09",
  "Delaware", "DE", "Del.", "10",
  "District of Columbia", "DC", "D.C.", "11",
  "Florida", "FL", "Fla.", "12",
  "Georgia", "GA", "Ga.", "13",
  "Hawaii", "HI", "Hawaii", "15",
  "Idaho", "ID", "Idaho", "16",
  "Illinois", "IL", "Ill.", "17",
  "Indiana", "IN", "Ind.", "18",
  "Iowa", "IA", "Iowa", "19",
  "Kansas", "KS", "Kan.", "20",
  "Kentucky", "KY", "Ky.", "21",
  "Louisiana", "LA", "La.", "22",
  "Maine", "ME", "Maine", "23",
  "Maryland", "MD", "Md.", "24",
  "Massachusetts", "MA", "Mass.", "25",
  "Michigan", "MI", "Mich.", "26",
  "Minnesota", "MN", "Minn.", "27",
  "Mississippi", "MS", "Miss.", "28",
  "Missouri", "MO", "Mo.", "29",
  "Montana", "MT", "Mont.", "30",
  "Nebraska", "NE", "Neb.", "31",
  "Nevada", "NV", "Nev.", "32",
  "New Hampshire", "NH", "N.H.", "33",
  "New Jersey", "NJ", "N.J.", "34",
  "New Mexico", "NM", "N.M.", "35",
  "New York", "NY", "N.Y.", "36",
  "North Carolina", "NC", "N.C.", "37",
  "North Dakota", "ND", "N.D.", "38",
  "Ohio", "OH", "Ohio", "39",
  "Oklahoma", "OK", "Okla.", "40",
  "Oregon", "OR", "Ore.", "41",
  "Pennsylvania", "PA", "Pa.", "42",
  "Rhode Island", "RI", "R.I.", "44",
  "South Carolina", "SC", "S.C.", "45",
  "South Dakota", "SD", "S.D.", "46",
  "Tennessee", "TN", "Tenn.", "47",
  "Texas", "TX", "Texas", "48",
  "Utah", "UT", "Utah", "49",
  "Vermont", "VT", "Vt.", "50",
  "Virginia", "VA", "Va.", "51",
  "Washington", "WA", "Wash.", "53",
  "West Virginia", "WV", "W.Va.", "54",
  "Wisconsin", "WI", "Wis.", "55",
  "Wyoming", "WY", "Wyo.", "56",
  "Puerto Rico", "PR", "Puerto Rico", "72"
)

save(cpi_u, file = "data/cpi_u.rda", compress = "xz")
save(state_info, file = "data/state_info.rda", compress = "xz")
