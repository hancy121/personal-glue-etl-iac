cd ~/SageMaker/stage4-notebooks/stage4_validations

for f in scripts/03_monthly_traffic.R scripts/04_model_accuracy.R scripts/05_feature_drift.R scripts/06_year_over_year.R; do
    echo "===== $f ====="
    wc -l "$f"
    head -n 3 "$f"
done
