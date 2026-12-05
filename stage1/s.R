
cat("====================================\n")
cat("INSTALLING R PACKAGES\n")
cat("====================================\n")

# ------------------------------------------------------------
# 1. Locate Module 00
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

cat("Reading:", pkg_file, "\n")

# ------------------------------------------------------------
# 2. Parse Module 00 without executing it
# ------------------------------------------------------------

parsed_code <- tryCatch(
  parse(file = pkg_file),
  error = function(e) {
    stop(
      paste(
        "Failed to parse Module 00:",
        conditionMessage(e)
      )
    )
  }
)

# ------------------------------------------------------------
# 3. Find required_packages assignment
# ------------------------------------------------------------

package_expression <- NULL

for (expr in parsed_code) {

  if (
    is.call(expr) &&
    length(expr) >= 3L &&
    as.character(expr[[1]])[1] %in% c("<-", "=") &&
    identical(expr[[2]], as.name("required_packages"))
  ) {

    package_expression <- expr[[3]]
    break

  }
}

if (is.null(package_expression)) {
  stop(
    paste(
      "Could not find required_packages assignment in",
      pkg_file,
      ". Check the variable name in Module 00."
    )
  )
}

# Evaluate only the package vector expression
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
  stop("required_packages contains an empty package name.")
}

cat("\nPackages discovered:\n")
print(packages)

cat("\nTotal packages:", length(packages), "\n")

# ------------------------------------------------------------
# 4. Identify missing packages
# ------------------------------------------------------------

installed <- rownames(installed.packages())

missing_pkgs <- setdiff(
  packages,
  installed
)

cat("\nMissing packages:\n")
print(missing_pkgs)

# ------------------------------------------------------------
# 5. Install missing packages
# ------------------------------------------------------------

failed_installs <- character(0)

if (length(missing_pkgs) > 0L) {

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

        cat("SUCCESS:", pkg, "\n")

      } else {

        cat("FAILED VERIFICATION:", pkg, "\n")
        failed_installs <<- c(failed_installs, pkg)

      }

    }, error = function(e) {

      cat(
        "INSTALLATION ERROR:",
        pkg,
        ":",
        conditionMessage(e),
        "\n"
      )

      failed_installs <<- c(failed_installs, pkg)

    })
  }
}

# ------------------------------------------------------------
# 6. Final validation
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
      paste(unique(failed), collapse = ", ")
    )
  )

}

cat("\n====================================\n")
cat("ALL_PACKAGES_OK\n")
cat("====================================\n")
