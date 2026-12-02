# dowloading the csv file from zenodo
cv_risk_path <- here::here("data", "cv-risk.csv")
if (!fs::file_exists(cv_risk_path)) {
  download.file(
    "https://r-cubed-advanced.rostools.org/data/cv-risk.csv",
    destfile = cv_risk_path,
    # For in Windows users.
    mode = "wb"
  )
}

# reading the file to see what it looks like
readr::read_csv(here::here("data/cv-risk.csv"))


# Take a look through the dataset’s Zenodo page if you’d like to learn more about
# the data, though this isn’t required as we will go through it during the workshop.

r3::check_project_setup_advanced()
