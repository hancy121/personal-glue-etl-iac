
cat("====================================\n")
cat("INSTALLING R PACKAGES\n")
cat("====================================\n")

pkg_file <- "Code/00_packages_and_configuration.R"

if (!file.exists(pkg_file)) {
  stop(paste("Package file not found:", pkg_file))
}

source_lines <- readLines(pkg_file, warn = FALSE)

# Locate required_packages declaration
start_line <- grep(
  "^required_packages\\s*<-\\s*c\\(",
  source_lines
)

if (length(start_line) != 1L) {
  stop("Could not uniquely locate required_packages in Module 00.")
}

end_line <- start_line

while (
  end_line <= length(source_lines) &&
  !grepl("\\)", source_lines[end_line])
) {
  end_line <- end_line + 1L
}

if (end_line > length(source_lines)) {
  stop("Incomplete required_packages declaration.")
}

package_block <- source_lines[start_line:end_line]

# Extract package names
package_names <- unlist(
  regmatches(
    package_block,
    gregexpr('"[^"]+"', package_block)
  )
)

packages <- unique(gsub('"', "", package_names))

if (length(packages) == 0L) {
  stop("No packages found in required_packages.")
}

cat("\nPackages discovered:\n")
print(packages)

# Identify missing packages
installed <- rownames(installed.packages())
missing_pkgs <- setdiff(packages, installed)

cat("\nMissing packages:\n")
print(missing_pkgs)

# Install missing packages
for (pkg in missing_pkgs) {

  cat("\nInstalling:", pkg, "\n")

  install.packages(
    pkg,
    repos = "https://cloud.r-project.org"
  )

  if (!(pkg %in% rownames(installed.packages()))) {
    stop(paste("Package installation failed:", pkg))
  }
}

# Validate all required packages
failed <- packages[
  !vapply(packages, requireNamespace, logical(1), quietly = TRUE)
]

if (length(failed) > 0L) {
  stop(
    paste(
      "FAILED_PACKAGES:",
      paste(failed, collapse = ", ")
    )
  )
}

cat("\n====================================\n")
cat("ALL_PACKAGES_OK\n")
cat("====================================\n")
