
cat("====================================\n")
cat("INSTALLING R PACKAGES\n")
cat("====================================\n")

# ------------------------------------------------------------
# 1. Read Module 00 downloaded from S3 by GitHub Actions
# ------------------------------------------------------------

pkg_file <- "Code/00_packages_and_configuration.R"

if (!file.exists(pkg_file)) {
  stop(
    paste(
      "Module 00 not found:",
      normalizePath(pkg_file, mustWork = FALSE)
    )
  )
}

cat("Reading Module 00:", pkg_file, "\n")

# ------------------------------------------------------------
# 2. Parse Module 00 without executing the entire script
# ------------------------------------------------------------

parsed_code <- tryCatch(
  parse(file = pkg_file),
  error = function(e) {
    stop(
      paste(
        "Module 00 parsing failed:",
        conditionMessage(e)
      )
    )
  }
)

# ------------------------------------------------------------
# 3. Recursively find required_packages assignment
# ------------------------------------------------------------

find_package_assignment <- function(expr) {

  if (!is.call(expr)) {
    return(NULL)
  }

  # Check whether this expression assigns required_packages
  if (
    length(expr) >= 3L &&
    as.character(expr[[1]])[1] %in% c("<-", "=") &&
    is.symbol(expr[[2]]) &&
    identical(as.character(expr[[2]]), "required_packages")
  ) {
    return(expr[[3]])
  }

  # Search nested expressions
  for (i in seq_along(expr)) {

    result <- find_package_assignment(expr[[i]])

    if (!is.null(result)) {
      return(result)
    }
  }

  NULL
}

package_expression <- NULL

for (expr in parsed_code) {

  package_expression <- find_package_assignment(expr)

  if (!is.null(package_expression)) {
    break
  }
}

if (is.null(package_expression)) {
  stop(
    paste(
      "Could not find required_packages assignment in",
      pkg_file,
      ". Verify the variable name in the S3 version of Module 00."
    )
  )
}

# ------------------------------------------------------------
# 4. Extract package names
# ------------------------------------------------------------

packages <- tryCatch(
  eval(package_expression, envir = baseenv()),
  error = function(e) {
    stop(
      paste(
        "Failed to extract package list:",
        conditionMessage(e)
      )
    )
  }
)

if (
  !is.character(packages) ||
  length(packages) == 0L ||
  anyNA(packages)
) {
  stop("required_packages must contain valid package names.")
}

packages <- unique(trimws(packages))

if (any(packages == "")) {
  stop("required_packages contains empty package names.")
}

cat("\nPackages discovered:\n")
print(packages)

cat("\nTotal packages:", length(packages), "\n")

# ------------------------------------------------------------
# 5. Identify missing packages
# ------------------------------------------------------------

installed <- rownames(installed.packages())

missing_pkgs <- setdiff(
  packages,
  installed
)

cat("\nMissing packages:\n")
print(missing_pkgs)

# ------------------------------------------------------------
# 6. Install missing packages
# ------------------------------------------------------------

failed_installs <- character(0)

for (pkg in missing_pkgs) {

  cat("\n====================================\n")
  cat("INSTALLING:", pkg, "\n")
  cat("====================================\n")

  tryCatch({

    install.packages(
      pkg,
      repos = "https://cloud.r-project.org",
      dependencies = TRUE
    )

    if (requireNamespace(pkg, quietly = TRUE)) {

      cat("INSTALLATION SUCCESS:", pkg, "\n")

    } else {

      cat("INSTALLATION VERIFICATION FAILED:", pkg, "\n")
      failed_installs <<- c(failed_installs, pkg)

    }

  }, error = function(e) {

    cat(
      "INSTALLATION ERROR:",
      pkg,
      "-",
      conditionMessage(e),
      "\n"
    )

    failed_installs <<- c(failed_installs, pkg)

  })
}

# ------------------------------------------------------------
# 7. Final validation
# ------------------------------------------------------------

cat("\n====================================\n")
cat("VALIDATING REQUIRED PACKAGES\n")
cat("====================================\n")

failed <- packages[
  !vapply(
    packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

failed <- unique(c(failed, failed_installs))

if (length(failed) > 0L) {
  stop(
    paste(
      "PACKAGE_INSTALL_FAILURES:",
      paste(failed, collapse = ", ")
    )
  )
}

cat("\n====================================\n")
cat("ALL_PACKAGES_OK\n")
cat("====================================\n")
