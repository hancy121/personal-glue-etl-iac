import os

base = "/home/ec2-user/SageMaker/stage3-notebooks/stage3_validations"

paths = [
    f"{base}/work/validation/daily_validation_result.rds",
    f"{base}/work/daily_validation_result.rds",
    f"{base}/input/daily_validation_result.rds",
]

for path in paths:
    print(path)
    print("Exists:", os.path.exists(path))
    if os.path.exists(path):
        print("Size:", os.path.getsize(path))
    print("-" * 60)
