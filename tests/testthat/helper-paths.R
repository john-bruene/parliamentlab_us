# Tests run from tests/testthat; the project root is two levels up
proj_path <- function(...) file.path("..", "..", ...)
invisible(Sys.setlocale("LC_CTYPE", "en_US.UTF-8"))
KEYS <- c(paste0("H", 107:119), paste0("S", 107:119))
terms <- setNames(lapply(KEYS, function(k) readRDS(proj_path("data", paste0(k, "_umap.rds")))), KEYS)
