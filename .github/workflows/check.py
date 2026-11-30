cd "$HOME/SageMaker/stage4-notebooks/stage4_validations"

Rscript -e "parse('scripts/00_validation_config.R'); parse('scripts/01_daily_validation.R'); parse('scripts/02_weekly_validation.R'); cat('SYNTAX CHECK PASSED\n')"
