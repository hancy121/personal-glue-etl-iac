R_SCRIPT="$HOME/SageMaker/stage3-notebooks/stage3_validations/r-validation-env/bin/Rscript"

"$R_SCRIPT" -e "source('scripts/00_validation_config.R'); cat('STAGE 4 CONFIGURATION LOADED SUCCESSFULLY\n')"
