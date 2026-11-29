import subprocess
import os
from datetime import datetime

BASE_DIR = (
    "/home/ec2-user/SageMaker/stage3-notebooks/"
    "stage3_validations"
)

RSCRIPT = (
    BASE_DIR +
    "/r-validation-env/bin/Rscript"
)

RUNNER = (
    BASE_DIR +
    "/code/run_validation_reports.R"
)

LOG_DIR = BASE_DIR + "/logs"
os.makedirs(LOG_DIR, exist_ok=True)

LOG_FILE = os.path.join(
    LOG_DIR,
    f"validation_run_{datetime.now().strftime('%Y%m%d_%H%M%S')}.log"
)

# Verify required files
assert os.path.isfile(RSCRIPT), f"Rscript not found: {RSCRIPT}"
assert os.path.isfile(RUNNER), f"Runner not found: {RUNNER}"

print("Starting Stage 3 Validation Pipeline...")
print("Runner:", RUNNER)
print("Log:", LOG_FILE)

with open(LOG_FILE, "w") as log:
    process = subprocess.Popen(
        [RSCRIPT, RUNNER],
        stdout=subprocess.PIPE,
        stderr=subprocess.STDOUT,
        text=True,
        bufsize=1
    )

    for line in process.stdout:
        print(line, end="")
        log.write(line)
        log.flush()

    return_code = process.wait()

print("\n" + "=" * 60)

if return_code == 0:
    print("VALIDATION PIPELINE COMPLETED")
else:
    print(f"VALIDATION PIPELINE FAILED: EXIT CODE {return_code}")

print("Execution log:", LOG_FILE)
