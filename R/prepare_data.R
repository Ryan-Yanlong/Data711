prepare_data <- function(path) {
  raw <- read.csv(path, colClasses = "character")
  indicators <- c(DIA01 = "diabetes", TOB04 = "smoking",
                  NPW14 = "obesity", NPW06 = "inactivity")
  rows <- subset(raw, DataSource == "BRFSS" & StratificationID1 == "OVR" &
                   YearStart == YearEnd & YearStart %in% 2019:2023 &
                   QuestionID %in% names(indicators))
  rows$indicator <- unname(indicators[rows$QuestionID])
  rows$rate <- as.numeric(rows$DataValue)
  stopifnot(all(is.na(rows$rate) | (rows$rate >= 0 & rows$rate <= 100)))

  make_panel <- function(selection, variables) {
    keys <- c("LocationAbbr", "YearStart")
    long <- selection[c(keys, "indicator", "rate")]
    stopifnot(!anyDuplicated(long[c(keys, "indicator")]))
    wide <- reshape(long, idvar = keys, timevar = "indicator", direction = "wide")
    names(wide) <- sub("^rate[.]", "", names(wide))
    names(wide)[1:2] <- c("state", "year")
    out <- wide[complete.cases(wide[variables]), c("state", "year", variables)]
    out[order(out$state, out$year), ]
  }

  cross_section <- subset(rows, YearStart == "2023" &
                            DataValueTypeID == "CRDPREV" &
                            LocationAbbr %in% c(state.abb, "DC") &
                            indicator %in% c("diabetes", "inactivity"))
  panel <- subset(rows, DataValueTypeID == "AGEADJPREV" &
                    LocationAbbr %in% state.abb)
  cross_section <- make_panel(cross_section, c("diabetes", "inactivity"))
  panel <- make_panel(panel, c("diabetes", "smoking", "obesity", "inactivity"))
  write.csv(cross_section, "data/analysis/crude_2023.csv", row.names = FALSE)
  write.csv(panel, "data/analysis/age_adjusted_2019_2023.csv", row.names = FALSE)
}
