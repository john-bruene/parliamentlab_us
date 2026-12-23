# scripts/deploy.R
#
# Puts the committed version of the app on Posit Connect Cloud.
#
#   Rscript scripts/deploy.R [folder with the portraits]
#
# The upload is assembled in a temporary folder outside iCloud from the last
# commit plus the portraits, which are not in git. Leaves out what the app does
# not read. rsconnect/ holds the id of the app, so an update replaces it and
# keeps its address.

portraits <- commandArgs(TRUE)[1]
if (is.na(portraits)) portraits <- file.path("www", "portraits")
stopifnot(file.exists("server.R"), dir.exists(portraits))

stage <- file.path(tempfile("deploy_"), "parliamentlab_us")
dir.create(stage, recursive = TRUE)
tar <- tempfile(fileext = ".tar")
stopifnot(system2("git", c("archive", "-o", shQuote(tar), "HEAD")) == 0)
utils::untar(tar, exdir = stage)
unlink(file.path(stage, c("docs", "tests", "scripts", "CLAUDE.md")), recursive = TRUE)
unlink(Sys.glob(file.path(stage, "data", "US_*.rds")))

dir.create(file.path(stage, "www", "portraits"), showWarnings = FALSE)
photos <- list.files(portraits, "\\.jpg$", full.names = TRUE)
stopifnot(length(photos) > 1000, all(file.copy(photos, file.path(stage, "www", "portraits"))))

# A copy cut short by iCloud would only show up once the app is live
files <- list.files(stage, recursive = TRUE, full.names = TRUE)
stopifnot("empty files in the upload" = all(file.size(files) > 0))
for (f in list.files(file.path(stage, "data"), "\\.rds$", full.names = TRUE)) invisible(readRDS(f))
cat(length(files), "files,", round(sum(file.size(files)) / 1e6), "MB\n")

rsconnect::deployApp(stage, appName = "parliamentlab-us", appTitle = "parliamentlab-us",
                     account = "john-bruene", server = "connect.posit.cloud",
                     appVisibility = "public", launch.browser = FALSE, lint = FALSE, forceUpdate = TRUE)
file.copy(file.path(stage, "rsconnect"), ".", recursive = TRUE)
