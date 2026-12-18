## code to prepare `hsbdemo` dataset
## CSV copy of https://stats.oarc.ucla.edu/stat/data/hsbdemo.dta
hsbdemo <- readr::read_csv("https://raw.githubusercontent.com/rlowrance/re/master/hsbdemo.csv")
hsbdemo <- hsbdemo |> dplyr::select(-1)
readr::write_csv(hsbdemo, "data-raw/hsbdemo.csv")
usethis::use_data(hsbdemo, overwrite = TRUE)
