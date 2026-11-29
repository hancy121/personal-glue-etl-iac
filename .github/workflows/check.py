import os

validation_dir = (
    "/home/ec2-user/SageMaker/stage3-notebooks/"
    "stage3_validations/work/validation"
)

for filename in [
    "monthly_model_accuracy_store_date_detail.csv",
    "monthly_model_accuracy_detail.rds"
]:
    path = os.path.join(validation_dir, filename)
    print(filename, "EXISTS:", os.path.exists(path))
