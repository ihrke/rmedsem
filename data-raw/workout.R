## code to prepare `workout` dataset
workout <- haven::read_dta("data-raw/workout.dta")
# plain numeric columns; the labels are in the documentation (R/data.R)
workout[] <- lapply(workout, as.numeric)

usethis::use_data(workout, overwrite = TRUE)
