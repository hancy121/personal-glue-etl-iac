
cat("====================================\n")
cat("INSTALLING R PACKAGES\n")
cat("====================================\n")

# Module 00 package declaration
pkg_file <- "Code/00_packages_and_configuration.R"

if (!file.exists(pkg_file)) {
  stop(paste("Package file not found:", pkg_file))
}

# Read Module 00 and remove leading/trailing whitespace
source_lines <- trimws(
  readLines(pkg_file, warn = FALSE)
)

# Locate required_packages declaration
start_line <- grep(
  "^required_packages\\s*<-\\s*c\\s*\\(",
  source_lines
)

if (length(start_line) != 1L) {
  stop(
    paste(
      "Could not uniquely locate required_packages.",
      "Matches found:", length(start_line)
    )
  )
}

# Locate the closing parenthesis
remaining_lines <- seq(
  from = start_line,
  to = length(source_lines)
)

closing_line <- remaining_lines[
  grepl(
    "^\\)\\s*,?\\s*(#.*)?$",
    source_lines[remaining_lines]
  )
]

if (length(closing_line) == 0L) {
  stop("Incomplete required_packages declaration.")
}

end_line <- closing_line[1]

# Extract package declaration block
package_block <- source_lines[start_line:end_line]

# Extract package names inside double quotes
package_names <- unlist(
  regmatches(
    package_block,
    gregexpr('"[^"]+"', package_block)
  ),
  use.names = FALSE
)

packages <- unique(
  gsub('"', "", package_names, fixed = TRUE)
)

if (length(packages) == 0L) {
  stop("No packages found in required_packages.")
}

cat("\nPackages discovered:\n")
print(packages)

# Identify missing packages
installed <- rownames(installed.packages())

missing_pkgs <- setdiff(
  packages,
  installed
)

cat("\nMissing packages:\n")
print(missing_pkgs)

# Install missing packages
failed_installs <- character(0)

for (pkg in missing_pkgs) {

  cat("\n====================================\n")
  cat("INSTALLING:", pkg, "\n")
  cat("====================================\n")

  tryCatch({

    install.packages(
      pkg,
      repos = "https://cloud.r-project.org"
    )

    # Verify installation
    if (!requireNamespace(pkg, quietly = TRUE)) {
      failed_installs <<- c(failed_installs, pkg)
      cat("INSTALLATION VERIFICATION FAILED:", pkg, "\n")
    } else {
      cat("INSTALLATION SUCCESS:", pkg, "\n")
    }

  }, error = function(e) {

    failed_installs <<- c(failed_installs, pkg)

    cat(
      "INSTALLATION ERROR:",
      pkg,
      "-",
      conditionMessage(e),
      "\n"
    )
  })
}

# Stop if any package installation failed
if (length(failed_installs) > 0L) {
  stop(
    paste(
      "PACKAGE_INSTALL_FAILURES:",
      paste(unique(failed_installs), collapse = ", ")
    )
  )
}

# Final package validation
cat("\n====================================\n")
cat("VALIDATING ALL REQUIRED PACKAGES\n")
cat("====================================\n")

failed <- packages[
  !vapply(
    packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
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
