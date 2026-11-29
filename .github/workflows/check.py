import subprocess
import os

traffic_history_file = (
    "/home/ec2-user/SageMaker/stage3-notebooks/"
    "stage3_validations/input/full_traffic_history.rds"
)

diagnostic_code = r'''
x <- readRDS(Sys.getenv("TRAFFIC_HISTORY_FILE"))

cat("\nOBJECT CLASS:\n")
print(class(x))

cat("\nCOLUMN NAMES:\n")
print(names(x))

cat("\nSTRUCTURE:\n")
str(x, max.level = 1)

cat("\nFIRST 5 ROWS:\n")
print(head(x, 5))
'''

env = os.environ.copy()
env["TRAFFIC_HISTORY_FILE"] = traffic_history_file

result = subprocess.run(
    [str(RSCRIPT), "-e", diagnostic_code],
    env=env,
    capture_output=True,
    text=True
)

print(result.stdout)
print(result.stderr)
