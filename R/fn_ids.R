### wrestler_id parsing
###
### wrestler_id looks like "First Last_startYear-endYear" (e.g.
### "Cael Sanderson_1999-2002"). These pull the pieces back out.

library(stringr)

id_name <- function(x) str_remove(x, "_[0-9]{4}-[0-9]{4}$")

id_years <- function(x) str_extract(x, "[0-9]{4}-[0-9]{4}$")

id_start <- function(x) as.numeric(str_sub(id_years(x), 1, 4))

id_end <- function(x) as.numeric(str_sub(id_years(x), 6, 9))
