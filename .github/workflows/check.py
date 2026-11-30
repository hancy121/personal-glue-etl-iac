sed -i 's|stage4_output_dir <- file.path(input_dir, "stage4_output")|stage4_output_dir <- file.path(project_root, "data", "previous_output")|' stage4_validations/scripts/00_validation_config.R

grep -n "stage4_output_dir" stage4_validations/scripts/00_validation_config.R

cd ~/SageMaker/stage4-notebooks/stage4_validations

conda run -n R Rscript scripts/03_monthly_traffic.R
