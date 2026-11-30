R_SCRIPT="$HOME/SageMaker/stage3-notebooks/stage3_validations/r-validation-env/bin/Rscript"

"$R_SCRIPT" -e 'install.packages("readr", repos="https://cloud.r-project.org")'


"$R_SCRIPT" -e "source('scripts/00_validation_config.R'); cat('STAGE 4 CONFIGURATION LOADED SUCCESSFULLY\n')"



aws s3 cp scripts/00_validation_config.R \
s3://analytics-ea-ds-dev/ELASTICITY/Stage4_Validation/Code/scripts/00_validation_config.R \
--region us-east-2
