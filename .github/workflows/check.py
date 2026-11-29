================ CELL 1 ================

# CELL 1 — ONE-TIME R ENVIRONMENT SETUP
# Run once. On later notebook sessions, it verifies and reuses the environment.

from pathlib import Path
import shutil
import subprocess

BASE_DIR = Path(
    "/home/ec2-user/SageMaker/"
    "stage3-notebooks/stage3_validations"
)
R_ENV_DIR = BASE_DIR / "r-validation-env"
R_SCRIPT = R_ENV_DIR / "bin" / "Rscript"

BASE_DIR.mkdir(parents=True, exist_ok=True)

if not R_SCRIPT.exists():
    managers = [
        shutil.which("mamba"),
        shutil.which("conda"),
        "/home/ec2-user/anaconda3/bin/conda",
        "/opt/conda/bin/conda",
    ]
    CONDA = next(
        (Path(p) for p in managers if p and Path(p).exists()),
        None,
    )

    if CONDA is None:
        raise RuntimeError("Conda/Mamba not found. Cannot create the R environment.")

    packages = [
        "r-base=4.4",
        "r-data.table",
        "r-jsonlite",
        "r-openxlsx",
        "r-recipes",
        "r-parsnip",
        "r-xgboost",
    ]

    command = [
        str(CONDA), "create", "--yes",
        "--prefix", str(R_ENV_DIR),
        "--channel", "conda-forge",
        "--strict-channel-priority",
        *packages,
    ]

    print("Creating persistent R environment...")
    subprocess.run(command, check=True)
else:
    print("Existing R environment found. Reusing it.")

if not R_SCRIPT.exists():
    raise RuntimeError(f"Rscript not found: {R_SCRIPT}")

package_check = r'''
required <- c(
  "data.table", "jsonlite", "openxlsx",
  "recipes", "parsnip", "xgboost"
)

missing <- required[
  !vapply(required, requireNamespace, logical(1), quietly = TRUE)
]

if (length(missing)) {
  stop(
    paste("Missing R packages:", paste(missing, collapse = ", ")),
    call. = FALSE
  )
}

cat("R version:", as.character(getRversion()), "\n")
for (p in required) {
  cat(p, as.character(packageVersion(p)), "\n")
}
cat("R ENVIRONMENT READY\n")
'''

subprocess.run(
    [str(R_SCRIPT), "-e", package_check],
    check=True,
)

print("Cell 1 complete. Run this cell again only to verify the environment.")
