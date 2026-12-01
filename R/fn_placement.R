### Placement as an ordered category
###
### NCAA finishes rank First (best) -> Eighth; everyone else is "DNP".
###
### Note: DT sends factor columns to the browser as plain strings, so an ordered
### factor ALONE does not make a placement column sort 1->8 in a datatable. Pair
### it with a hidden placement_rank() column + columnDefs `orderData` (see
### mod_season_table.R and mod_brackets.R).

placement_levels <- c(
  "First", "Second", "Third", "Fourth",
  "Fifth", "Sixth", "Seventh", "Eighth"
)

# Ordered factor; NA / non-AA finishes collapse to "DNP" as the lowest level.
as_placement <- function(x) {
  x <- as.character(x)
  x[is.na(x) | !x %in% placement_levels] <- "DNP"
  factor(x, levels = c(placement_levels, "DNP"), ordered = TRUE)
}

# Integer sort key: First = 1 ... Eighth = 8, DNP = 9.
placement_rank <- function(x) as.integer(as_placement(x))
