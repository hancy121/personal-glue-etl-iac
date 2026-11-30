cd ~/SageMaker/stage4-notebooks/stage4_validations

python - <<'PY'
from pathlib import Path

p = Path("scripts/03_monthly_traffic.R")
s = p.read_text()

s = s.replace(
'''  mutate(
    is_predicted = str_detect(status, "imput|predict"),
    is_zero = str_detect(status, "zero")
  )''',
'''  mutate(
    is_actual = status == "complete",
    is_predicted = status == "imputed",
    is_zero = status == "complete_zero",
    is_missing = status == "missing"
  )'''
)

s = s.replace(
    'actual_rows = sum(!is_predicted & !is_zero, na.rm = TRUE),',
    'actual_rows = sum(is_actual, na.rm = TRUE),'
)

s = s.replace(
    'traffic_out[!is_predicted & !is_zero],',
    'traffic_out[is_actual],'
)

s = s.replace(
    'total_traffic = sum(traffic_out, na.rm = TRUE),',
    '''total_traffic = sum(
      traffic_out[is_actual | is_predicted | is_zero],
      na.rm = TRUE
    ),'''
)

p.write_text(s)
print("Monthly status classification updated.")
PY





conda run -n R Rscript scripts/03_monthly_traffic.R
