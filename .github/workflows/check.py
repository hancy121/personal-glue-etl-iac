import pandas as pd
import os

csv_path = (
    "/home/ec2-user/SageMaker/stage3-notebooks/"
    "stage3_validations/work/validation/"
    "monthly_model_accuracy_store_date_detail.csv"
)

df = pd.read_csv(csv_path, nrows=10)

print("Columns:")
print(df.columns.tolist())

print("\nFirst 10 rows:")
print(df.to_string(index=False))

print("\nFile size (MB):", round(os.path.getsize(csv_path) / (1024**2), 2))
