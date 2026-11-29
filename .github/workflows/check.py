import pandas as pd

file_path = "/home/ec2-user/SageMaker/stage3-notebooks/stage3_validations/input/traff_tbl_all_w_missing_merch_3.21_w_FY25.csv"

# Read only the column names
columns = pd.read_csv(file_path, nrows=0).columns.tolist()

print("Total columns:", len(columns))
print(columns)

# Read only 10 rows
sample = pd.read_csv(file_path, nrows=10)

display(sample)
