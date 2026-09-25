args <- commandArgs(trailingOnly = TRUE)
root <- if (length(args)) normalizePath(args[[1]], mustWork = TRUE) else normalizePath(".", mustWork = TRUE)
if (!file.exists(file.path(root, "DESCRIPTION"))) stop("Run from the agriClimateRisk source directory or pass its path.")

desc <- read.dcf(file.path(root, "DESCRIPTION"))
if (desc[1, "Package"] != "agriClimateRisk" || desc[1, "Version"] != "1.0.0") stop("Expected agriClimateRisk 1.0.0 source.")

cat("== agriClimateRisk 1.0.0 local release validation ==\n")
cat("R:", R.version.string, "\n")
cat("Platform:", R.version$platform, "\n")

run <- function(cmd, args, wd = root) {
  cat("\n>", cmd, paste(args, collapse = " "), "\n")
  status <- system2(cmd, args, stdout = "", stderr = "", wait = TRUE)
  if (!identical(status, 0L)) stop("Command failed with status ", status, ": ", cmd)
  invisible(status)
}

# Development-source gates before building.
r_files <- list.files(file.path(root, "R"), pattern = "\\.R$", full.names = TRUE)
for (f in r_files) parse(file = f)
cat("Parsed", length(r_files), "R source files.\n")

if (!requireNamespace("testthat", quietly = TRUE)) stop("Install testthat before final validation.")
test_res <- testthat::test_local(root, reporter = "summary", stop_on_failure = TRUE)

# Build canonical tarball in the parent directory.
parent <- dirname(root)
old <- setwd(parent); on.exit(setwd(old), add = TRUE)
r_exe <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "R.exe" else "R")
run(r_exe, c("CMD", "build", basename(root)), wd = parent)
tarball <- file.path(parent, "agriClimateRisk_1.0.0.tar.gz")
if (!file.exists(tarball)) stop("R CMD build did not create the expected 1.0.0 tarball.")

# Check the exact immutable tarball just produced.
run(r_exe, c("CMD", "check", "--as-cran", basename(tarball)), wd = parent)

sha256_file <- function(path) {
  ns_tools <- asNamespace("tools")
  if (exists("sha256sum", envir = ns_tools, inherits = FALSE)) {
    return(unname(get("sha256sum", envir = ns_tools)(path)))
  }
  if (requireNamespace("digest", quietly = TRUE)) {
    return(digest::digest(file = path, algo = "sha256", serialize = FALSE))
  }
  stop("SHA-256 requires R >= 4.5.0 or package 'digest' in R 4.3/4.4.")
}
sha <- sha256_file(tarball)
cat("\nCanonical tarball:", tarball, "\nSHA-256:", sha, "\n")

record <- c(
  paste0("date=", Sys.time()),
  paste0("R=", R.version.string),
  paste0("platform=", R.version$platform),
  paste0("tarball=", basename(tarball)),
  paste0("sha256=", sha)
)
writeLines(record, file.path(parent, "agriClimateRisk_1.0.0_LOCAL_VALIDATION_RECORD.txt"))
cat("\nCORE FINAL RELEASE GATE: PASS\n")
cat("Optional backend matrix must still be recorded separately when those integrations are part of the intended release environment.\n")
