kill 95581 2>/dev/null || true

ROOT="$HOME/SageMaker/stage4-notebooks/stage4_validations"
S3_CODE="s3://analytics-ea-ds-dev/ELASTICITY/Stage4_Validation/Code"

mkdir -p "$ROOT"/{scripts,notebooks,data/input,output/{daily,weekly,monthly,model_accuracy,feature_drift,year_over_year},logs}

touch "$ROOT"/scripts/{00_validation_config.R,01_daily_validation.R,02_weekly_validation.R,03_monthly_traffic.R,04_model_accuracy.R,05_feature_drift.R,06_year_over_year.R,07_run_all_reports.R}

aws s3 sync "$ROOT" "$S3_CODE" --region us-east-2 --exclude "*" --include "*.R" --include "*.ipynb" --only-show-errors

nohup bash -c 'while true; do aws s3 sync "$1" "$2" --region us-east-2 --exclude "*" --include "*.R" --include "*.ipynb" --only-show-errors; sleep 30; done' _ "$ROOT" "$S3_CODE" >/tmp/stage4_validation_s3_sync.log 2>&1 </dev/null &

echo "Watcher PID: $!"
echo "Created at: $ROOT"
