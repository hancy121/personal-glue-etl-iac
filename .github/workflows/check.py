validation_dir <- paste0(
  "/home/ec2-user/SageMaker/stage3-notebooks/",
  "stage3_validations/work_prod_model/validation"
)

daily_file <- file.path(
  validation_dir,
  "daily_validation_result.rds"
)

daily_result <- readRDS(daily_file)

cat("Available fields:\n")
print(names(daily_result))

cat("\nLatest publishable date:\n")
str(daily_result$latest_publishable_date)

cat("\nPipeline status:\n")
str(daily_result$pipeline_status)

cat("\nDate completeness:\n")
print(head(daily_result$date_completeness))
