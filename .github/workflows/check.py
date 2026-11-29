log_file = "/home/ec2-user/SageMaker/stage3-notebooks/stage3_validations/logs/stage3_validation_20261129_162144.log"

with open(log_file) as f:
    lines = f.readlines()

for i, line in enumerate(lines):
    if "DAILY VALIDATION" in line.upper() or "MODULE 09" in line.upper() or "ERROR" in line.upper():
        print("".join(lines[max(0, i-3):i+8]))
