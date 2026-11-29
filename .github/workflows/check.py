import subprocess

runner = "/home/ec2-user/SageMaker/stage3-notebooks/stage3_validations/code/run_validation_reports.R"

subprocess.run(
    [
        "/home/ec2-user/SageMaker/stage3-notebooks/stage3_validations/r-validation-env/bin/Rscript",
        runner
    ],
    check=True
)
