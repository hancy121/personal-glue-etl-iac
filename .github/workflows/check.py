import os
import subprocess

validation_dir = (
    "/home/ec2-user/SageMaker/stage3-notebooks/"
    "stage3_validations/work_prod_model/validation"
)

daily_file = os.path.join(
    validation_dir,
    "daily_validation_result.rds"
)

# Check whether the RDS file exists
if not os.path.exists(daily_file):
    raise FileNotFoundError(f"RDS file not found: {daily_file}")

r_code = r'''
args <- commandArgs(trailingOnly = TRUE)
daily_file <- args[1]

daily_result <- readRDS(daily_file)

cat("\n========== AVAILABLE FIELDS ==========\n")
print(names(daily_result))

cat("\n========== LATEST PUBLISHABLE DATE ==========\n")
str(daily_result$latest_publishable_date)

cat("\n========== PIPELINE STATUS ==========\n")
str(daily_result$pipeline_status)

cat("\n========== DATE COMPLETENESS ==========\n")

if (!is.null(daily_result$date_completeness)) {
    print(head(daily_result$date_completeness, 20))
} else {
    cat("date_completeness is NULL\n")
}

cat("\n========== COMPLETE OBJECT STRUCTURE ==========\n")
str(daily_result, max.level = 2)
'''

result = subprocess.run(
    ["Rscript", "-e", r_code, daily_file],
    capture_output=True,
    text=True
)

print("RETURN CODE:", result.returncode)
print("\n--- OUTPUT ---")
print(result.stdout)

if result.stderr:
    print("\n--- ERRORS ---")
    print(result.stderr)
