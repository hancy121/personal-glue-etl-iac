import subprocess

s3_model = (
    "s3://analytics-ea-ds-dev/ELASTICITY/Traffic_Model_Backfill/"
    "yearly-runs/nw9xdmgnb0fz/module07model-tuning/model/"
    "official_missing_days_model_merch_Q4_2026.rds"
)

local_model = (
    "/home/ec2-user/SageMaker/stage3-notebooks/"
    "stage3_validations/input/"
    "official_missing_days_model_merch_Q4_2026.rds"
)

subprocess.run(
    ["aws", "s3", "cp", s3_model, local_model],
    check=True
)
