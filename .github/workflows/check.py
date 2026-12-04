name: Create and Run Final Traffic Validation Pipeline

on:
  workflow_dispatch:
  push:
    branches:
      - final-traffic-pipeline
    paths:
      - "pipeline.py"
      - ".github/workflows/create_final_traffic_s3_modular_pipeline.yml"

permissions:
  id-token: write
  contents: read

concurrency:
  group: final-traffic-validation-pipeline
  cancel-in-progress: false

env:
  AWS_REGION: us-east-2
  AWS_ACCOUNT_ID: "992382587872"
  PIPELINE_NAME: final-traffic-validation-pipeline
  PIPELINE_SCRIPT: pipeline.py
  ECR_REPOSITORY: ea-fleet-analysis-final-traffic
  IMAGE_URI: 992382587872.dkr.ecr.us-east-2.amazonaws.com/ea-fleet-analysis-final-traffic:latest
  CODE_S3_BUCKET: analytics-ea-ds-dev
  CODE_S3_PREFIX: ELASTICITY/Final_Traffic_Pipeline/Code
  REFERENCE_DATA_S3_URI: s3://analytics-ea-ds-dev/ELASTICITY/Traffic_Model_Backfill/datasets/

jobs:
  create-update-and-run-pipeline:
    runs-on: ubuntu-latest
    environment: dev
    timeout-minutes: 40

    steps:
      - name: Checkout Code
        uses: actions/checkout@v4

      - name: Set Up Python
        uses: actions/setup-python@v5
        with:
          python-version: "3.11"

      - name: Validate Pipeline Script
        shell: bash
        run: |
          set -euo pipefail

          echo "Workflow: ${GITHUB_WORKFLOW}"
          echo "Branch: ${GITHUB_REF_NAME}"
          echo "Commit: ${GITHUB_SHA}"
          echo "Target SageMaker pipeline: ${PIPELINE_NAME}"
          echo "Pipeline definition file: ${PIPELINE_SCRIPT}"

          if [[ ! -f "${PIPELINE_SCRIPT}" ]]; then
            echo "ERROR: Pipeline definition file was not found: ${PIPELINE_SCRIPT}"
            exit 1
          fi

          if [[ ! -s "${PIPELINE_SCRIPT}" ]]; then
            echo "ERROR: Pipeline definition file is empty."
            exit 1
          fi

          python -m py_compile "${PIPELINE_SCRIPT}"

          python - <<'PY'
          import ast
          from pathlib import Path

          path = Path("pipeline.py")
          tree = ast.parse(path.read_text(encoding="utf-8"))

          values = {}
          for node in tree.body:
              if isinstance(node, ast.Assign):
                  for target in node.targets:
                      if isinstance(target, ast.Name) and target.id in {
                          "PIPELINE_NAME", "PREVIEW_ONLY"
                      }:
                          values[target.id] = ast.literal_eval(node.value)

          expected = {
              "PIPELINE_NAME": "final-traffic-validation-pipeline",
              "PREVIEW_ONLY": False,
          }

          for key, expected_value in expected.items():
              actual = values.get(key, object())
              if actual != expected_value:
                  raise SystemExit(
                      f"ERROR: {key} must be {expected_value!r}; found {actual!r}"
                  )

          print("Pipeline name and PREVIEW_ONLY settings validated.")
          PY

      - name: Configure AWS Credentials
        uses: aws-actions/configure-aws-credentials@v4
        with:
          role-to-assume: arn:aws:iam::992382587872:role/signet-gha-eadse-oidc-role
          aws-region: ${{ env.AWS_REGION }}

      - name: Validate AWS Identity
        shell: bash
        run: |
          set -euo pipefail

          aws sts get-caller-identity --region "${AWS_REGION}"

          actual_account="$(
            aws sts get-caller-identity \
              --region "${AWS_REGION}" \
              --query "Account" \
              --output text
          )"

          if [[ "${actual_account}" != "${AWS_ACCOUNT_ID}" ]]; then
            echo "ERROR: Wrong AWS account."
            echo "Expected: ${AWS_ACCOUNT_ID}"
            echo "Found: ${actual_account}"
            exit 1
          fi

      - name: Validate Runtime Scripts in S3
        shell: bash
        run: |
          set -euo pipefail

          required_files=(
            "00_packages_and_configuration.R"
            "01_setup_and_data_import.R.R"
            "02_feature_engineering_and_recipe.R.R"
            "03_model_scoring_and_output.R.R"
            "04_cds_incremental_export.R.R"
            "daily_validation.py"
            "fiscal_period_checker.py"
            "weekly_validation.py"
            "monthly_validation.R"
            "yoy_validation.py"
          )

          for file_name in "${required_files[@]}"; do
            object_key="${CODE_S3_PREFIX}/${file_name}"

            object_size="$(
              aws s3api head-object \
                --bucket "${CODE_S3_BUCKET}" \
                --key "${object_key}" \
                --region "${AWS_REGION}" \
                --query "ContentLength" \
                --output text
            )"

            if [[ -z "${object_size}" ]] || \
               [[ "${object_size}" == "None" ]] || \
               [[ "${object_size}" -le 0 ]]; then
              echo "ERROR: Missing or empty runtime script:"
              echo "s3://${CODE_S3_BUCKET}/${object_key}"
              exit 1
            fi

            echo "Validated ${file_name} (${object_size} bytes)"
          done

      - name: Validate Reference Calendar
        shell: bash
        run: |
          set -euo pipefail

          aws s3api head-object \
            --bucket analytics-ea-ds-dev \
            --key ELASTICITY/Traffic_Model_Backfill/datasets/time_dimension_tbl.csv \
            --region "${AWS_REGION}" >/dev/null

          echo "Validated time_dimension_tbl.csv"

      - name: Verify ECR Image
        shell: bash
        run: |
          set -euo pipefail

          image_digest="$(
            aws ecr describe-images \
              --repository-name "${ECR_REPOSITORY}" \
              --image-ids imageTag=latest \
              --region "${AWS_REGION}" \
              --query "imageDetails[0].imageDigest" \
              --output text
          )"

          if [[ -z "${image_digest}" ]] || [[ "${image_digest}" == "None" ]]; then
            echo "ERROR: Required ECR image was not found: ${IMAGE_URI}"
            exit 1
          fi

          echo "Validated image: ${IMAGE_URI}"
          echo "Image digest: ${image_digest}"

      - name: Install Python Dependencies
        shell: bash
        run: |
          set -euo pipefail

          python -m pip install --upgrade pip
          python -m pip install "sagemaker<3" boto3

          python - <<'PY'
          import boto3
          import sagemaker

          print("boto3:", boto3.__version__)
          print("sagemaker:", sagemaker.__version__)
          PY

      - name: Create or Update SageMaker Pipeline
        shell: bash
        env:
          SAGEMAKER_SUPPRESS_V2_WARNING: "1"
        run: |
          set -euo pipefail

          echo "Running pipeline definition: ${PIPELINE_SCRIPT}"
          python "${PIPELINE_SCRIPT}"

          pipeline_arn="$(
            aws sagemaker describe-pipeline \
              --pipeline-name "${PIPELINE_NAME}" \
              --region "${AWS_REGION}" \
              --query "PipelineArn" \
              --output text
          )"

          expected_arn="arn:aws:sagemaker:${AWS_REGION}:${AWS_ACCOUNT_ID}:pipeline/${PIPELINE_NAME}"

          if [[ "${pipeline_arn}" != "${expected_arn}" ]]; then
            echo "ERROR: Unexpected SageMaker pipeline ARN."
            echo "Expected: ${expected_arn}"
            echo "Found: ${pipeline_arn}"
            exit 1
          fi

          pipeline_status="$(
            aws sagemaker describe-pipeline \
              --pipeline-name "${PIPELINE_NAME}" \
              --region "${AWS_REGION}" \
              --query "PipelineStatus" \
              --output text
          )"

          if [[ "${pipeline_status}" != "Active" ]]; then
            echo "ERROR: Pipeline is not Active. Status: ${pipeline_status}"
            exit 1
          fi

          echo "Pipeline upsert verified: ${pipeline_arn}"

      - name: Verify Deployed Pipeline Definition
        shell: bash
        run: |
          set -euo pipefail

          aws sagemaker describe-pipeline \
            --pipeline-name "${PIPELINE_NAME}" \
            --region "${AWS_REGION}" \
            --query "PipelineDefinition" \
            --output text > deployed_pipeline_definition.json

          python - <<'PY'
          import json
          from pathlib import Path

          definition = json.loads(
              Path("deployed_pipeline_definition.json").read_text(encoding="utf-8")
          )

          steps = definition.get("Steps", [])
          names = [step.get("Name", "") for step in steps]

          required = [
              "Stage4PackagesAndConfiguration",
              "Stage4SetupAndDataImport",
              "Stage4FeatureEngineeringAndRecipe",
              "Stage4ModelScoringAndOutput",
              "Stage4CdsIncrementalExport",
              "DailyTrafficValidation",
              "FiscalPeriodChecker",
              "RunWeeklyValidationIfDue",
              "RunMonthlyValidationIfDue",
              "RunYearlyValidationIfDue",
          ]

          missing = [name for name in required if name not in names]
          if missing:
              raise SystemExit(
                  "Deployed pipeline is missing required steps: "
                  + ", ".join(missing)
                  + f"\nActual steps: {names}"
              )

          print("Verified deployed pipeline steps:")
          for name in names:
              print(f"- {name}")
          PY

      - name: Start Validation Pipeline Execution
        id: start_execution
        shell: bash
        run: |
          set -euo pipefail

          execution_name="github-validation-%s-%s" \
            "$(date -u +%Y%m%d-%H%M%S)" "${GITHUB_SHA:0:7}"

          execution_arn="$(
            aws sagemaker start-pipeline-execution \
              --pipeline-name "${PIPELINE_NAME}" \
              --pipeline-execution-display-name "${execution_name}" \
              --region "${AWS_REGION}" \
              --query "PipelineExecutionArn" \
              --output text
          )"

          expected_prefix="arn:aws:sagemaker:${AWS_REGION}:${AWS_ACCOUNT_ID}:pipeline/${PIPELINE_NAME}/execution/"

          if [[ "${execution_arn}" != "${expected_prefix}"* ]]; then
            echo "ERROR: Unexpected pipeline execution ARN: ${execution_arn}"
            exit 1
          fi

          echo "execution_arn=${execution_arn}" >> "${GITHUB_OUTPUT}"
          echo "Started pipeline execution: ${execution_arn}"

      - name: Confirm Execution Registration
        shell: bash
        env:
          PIPELINE_EXECUTION_ARN: ${{ steps.start_execution.outputs.execution_arn }}
        run: |
          set -euo pipefail

          status="$(
            aws sagemaker describe-pipeline-execution \
              --pipeline-execution-arn "${PIPELINE_EXECUTION_ARN}" \
              --region "${AWS_REGION}" \
              --query "PipelineExecutionStatus" \
              --output text
          )"

          if [[ -z "${status}" ]] || [[ "${status}" == "None" ]]; then
            echo "ERROR: SageMaker did not return an execution status."
            exit 1
          fi

          echo "Execution registered. Current status: ${status}"
          echo "The pipeline may still be running; this step does not wait for completion."

      - name: Upload Deployment Artifacts
        if: always()
        uses: actions/upload-artifact@v4
        with:
          name: final-traffic-validation-pipeline-definition
          path: deployed_pipeline_definition.json
          if-no-files-found: ignore
          retention-days: 30

      - name: Deployment Summary
        if: always()
        shell: bash
        env:
          PIPELINE_EXECUTION_ARN: ${{ steps.start_execution.outputs.execution_arn }}
        run: |
          echo "========================================"
          echo "FINAL TRAFFIC VALIDATION PIPELINE"
          echo "========================================"
          echo "Pipeline: ${PIPELINE_NAME}"
          echo "Script: ${PIPELINE_SCRIPT}"
          echo "Execution ARN: ${PIPELINE_EXECUTION_ARN:-not-started}"
          echo "Code S3: s3://${CODE_S3_BUCKET}/${CODE_S3_PREFIX}/"
          echo "Reference data: ${REFERENCE_DATA_S3_URI}"
