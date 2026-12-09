import os

import boto3
import sagemaker
from sagemaker.processing import (
    ProcessingInput,
    ProcessingOutput,
    Processor,
)
from sagemaker.workflow.execution_variables import (
    ExecutionVariables,
)
from sagemaker.workflow.functions import Join
from sagemaker.workflow.parameters import ParameterString
from sagemaker.workflow.pipeline import Pipeline
from sagemaker.workflow.pipeline_context import PipelineSession
from sagemaker.workflow.steps import ProcessingStep


# =============================================================================
# PRODUCTION CONFIGURATION
# =============================================================================

AWS_REGION = os.getenv(
    "AWS_REGION",
    "us-east-2",
)

PROD_ACCOUNT_ID = os.getenv(
    "PROD_ACCOUNT_ID",
    "654654263141",
)

PIPELINE_NAME = os.getenv(
    "PIPELINE_NAME",
    "elasticity-model1-prod",
)

SAGEMAKER_EXECUTION_ROLE_ARN = os.getenv(
    "SAGEMAKER_EXECUTION_ROLE_ARN",
    (
        "arn:aws:iam::654654263141:"
        "role/signet-role-sagemaker"
    ),
)

DEFAULT_IMAGE_URI = os.environ[
    "MODEL1_IMAGE_URI"
]

DEFAULT_REFERENCE_DATA_S3_URI = os.getenv(
    "REFERENCE_DATA_S3_URI",
    (
        "s3://analytics-ea-ds-prod/Elasticity/"
        "input_output/reference_data/"
    ),
)

DEFAULT_RUN_OUTPUT_ROOT_S3_URI = os.getenv(
    "MODEL1_OUTPUT_ROOT",
    (
        "s3://analytics-ea-ds-prod/Elasticity/"
        "input_output/model1output/pipeline-runs"
    ),
)

DEFAULT_STAGE1_CARRY_FORWARD_S3_URI = os.getenv(
    "STAGE1_CARRY_FORWARD_S3_URI",
    (
        "s3://analytics-ea-ds-prod/Elasticity/"
        "input_output/reference_data/stage1"
    ),
)

DEFAULT_INSTANCE_TYPE = os.getenv(
    "DEFAULT_PROCESSING_INSTANCE_TYPE",
    "ml.m5.4xlarge",
)

PROCESSING_VOLUME_SIZE_GB = int(
    os.getenv(
        "DEFAULT_PROCESSING_VOLUME_SIZE_GB",
        "100",
    )
)

MAX_RUNTIME_SECONDS = 172800

# =============================================================================
# CONTAINER PATH CONFIGURATION
# The pipeline is the single source of truth for Processing mount paths.
# =============================================================================

CONTAINER_CODE_DIR = "/opt/ml/processing/code"
CONTAINER_INPUT_DATA_DIR = "/opt/ml/processing/input/data"
CONTAINER_UPSTREAM_DIR = "/opt/ml/processing/input/upstream"
CONTAINER_OUTPUT_DIR = "/opt/ml/processing/output"



# =============================================================================
# HARD PRODUCTION SAFETY CHECKS
# =============================================================================

EXPECTED_IMAGE_PREFIX = (
    f"{PROD_ACCOUNT_ID}.dkr.ecr."
    f"{AWS_REGION}.amazonaws.com/"
)

EXPECTED_ROLE_ARN = (
    f"arn:aws:iam::{PROD_ACCOUNT_ID}:"
    "role/signet-role-sagemaker"
)

if not DEFAULT_IMAGE_URI.startswith(
    EXPECTED_IMAGE_PREFIX
):
    raise ValueError(
        "MODEL1_IMAGE_URI is not in the Prod AWS account. "
        f"Expected prefix: {EXPECTED_IMAGE_PREFIX}; "
        f"received: {DEFAULT_IMAGE_URI}"
    )

if SAGEMAKER_EXECUTION_ROLE_ARN != EXPECTED_ROLE_ARN:
    raise ValueError(
        "Unexpected SageMaker execution role. "
        f"Expected: {EXPECTED_ROLE_ARN}; "
        f"received: {SAGEMAKER_EXECUTION_ROLE_ARN}"
    )

if "analytics-ea-ds-prod" not in (
    DEFAULT_REFERENCE_DATA_S3_URI
):
    raise ValueError(
        "Reference data URI is not in the Prod bucket."
    )

if "analytics-ea-ds-prod" not in (
    DEFAULT_RUN_OUTPUT_ROOT_S3_URI
):
    raise ValueError(
        "Model 1 output root is not in the Prod bucket."
    )

if "analytics-ea-ds-prod" not in (
    DEFAULT_STAGE1_CARRY_FORWARD_S3_URI
):
    raise ValueError(
        "Stage 1 carry-forward URI is not in the Prod bucket."
    )


# =============================================================================
# SAGEMAKER PIPELINE SESSION
# =============================================================================

boto_session = boto3.Session(
    region_name=AWS_REGION
)

sagemaker_session = PipelineSession(
    boto_session=boto_session
)


# =============================================================================
# PIPELINE PARAMETERS
# =============================================================================

docker_image_uri = ParameterString(
    name="DockerImageUri",
    default_value=DEFAULT_IMAGE_URI,
)

reference_data_s3_uri = ParameterString(
    name="ReferenceDataS3Uri",
    default_value=DEFAULT_REFERENCE_DATA_S3_URI,
)

run_output_root_s3_uri = ParameterString(
    name="RunOutputRootS3Uri",
    default_value=DEFAULT_RUN_OUTPUT_ROOT_S3_URI,
)

stage1_carry_forward_s3_uri = ParameterString(
    name="Stage1CarryForwardS3Uri",
    default_value=DEFAULT_STAGE1_CARRY_FORWARD_S3_URI,
)

run_mode = ParameterString(
    name="RunMode",
    default_value="sample",
)

model_version = ParameterString(
    name="ModelVersion",
    default_value="Q4_2026",
)

model_data_start_date = ParameterString(
    name="ModelDataStartDate",
    default_value="2021-02-01",
)

model_refresh_cutoff_date = ParameterString(
    name="ModelRefreshCutoffDate",
    default_value="2026-01-01",
)

processing_instance_type = ParameterString(
    name="ProcessingInstanceType",
    default_value=DEFAULT_INSTANCE_TYPE,
)

training_sample_size = ParameterString(
    name="TrainingSampleSize",
    default_value="50000",
)

validation_sample_size = ParameterString(
    name="ValidationSampleSize",
    default_value="10000",
)

parallel_workers = ParameterString(
    name="ParallelWorkers",
    default_value="4",
)


# =============================================================================
# EXECUTION-SPECIFIC S3 PREFIX
#
# Example:
# s3://.../pipeline-runs/<pipeline-execution-id>/
# =============================================================================

execution_output_root = Join(
    on="/",
    values=[
        run_output_root_s3_uri,
        ExecutionVariables.PIPELINE_EXECUTION_ID,
    ],
)


def module_output_uri(
    module_number: str,
):
    return Join(
        on="/",
        values=[
            execution_output_root,
            f"module{module_number}",
        ],
    )


# =============================================================================
# PROCESSOR AND INPUT/OUTPUT HELPERS
# =============================================================================

def create_processor(
    module_number: str,
    module_file: str,
) -> Processor:
    return Processor(
        image_uri=docker_image_uri,
        role=SAGEMAKER_EXECUTION_ROLE_ARN,
        instance_count=1,
        instance_type=processing_instance_type,
        volume_size_in_gb=PROCESSING_VOLUME_SIZE_GB,
        max_runtime_in_seconds=MAX_RUNTIME_SECONDS,
        base_job_name=(
            f"elasticity-model1-module-{module_number}"
        ),
        sagemaker_session=sagemaker_session,
        env={
            "MODULE_NAME": module_file,
            "PIPELINE_ENVIRONMENT": "prod",
            "RUN_MODE": run_mode,
            "MODEL_VERSION": model_version,
            "MODEL_DATA_START_DATE":
                model_data_start_date,
            "MODEL_REFRESH_CUTOFF_DATE":
                model_refresh_cutoff_date,
            "TRAINING_SAMPLE_SIZE":
                training_sample_size,
            "VALIDATION_SAMPLE_SIZE":
                validation_sample_size,
            "PARALLEL_WORKERS":
                parallel_workers,
            "INPUT_DATA_DIR": CONTAINER_INPUT_DATA_DIR,
            "UPSTREAM_ARTIFACTS_DIR": CONTAINER_UPSTREAM_DIR,
            "OUTPUT_DIR": CONTAINER_OUTPUT_DIR,
            "CODE_DIR": CONTAINER_CODE_DIR,
            "REQUIRES_UPSTREAM_ARTIFACTS": (
                "false" if module_number == "01" else "true"
            ),
            "PROMOTE_OUTPUTS":
                "false",
            "RUN_EXPLAINABILITY":
                "false",
        },
    )


def reference_data_input() -> ProcessingInput:
    return ProcessingInput(
        source=reference_data_s3_uri,
        destination=CONTAINER_INPUT_DATA_DIR,
        input_name="reference-data",
        s3_data_type="S3Prefix",
        s3_input_mode="File",
    )


def upstream_artifacts_input(
    upstream_step: ProcessingStep,
) -> ProcessingInput:
    upstream_s3_uri = (
        upstream_step
        .properties
        .ProcessingOutputConfig
        .Outputs["module-artifacts"]
        .S3Output
        .S3Uri
    )

    return ProcessingInput(
        source=upstream_s3_uri,
        destination=CONTAINER_UPSTREAM_DIR,
        input_name="upstream-artifacts",
        s3_data_type="S3Prefix",
        s3_input_mode="File",
    )


def module_artifacts_output(
    module_number: str,
) -> ProcessingOutput:
    return ProcessingOutput(
        source=CONTAINER_OUTPUT_DIR,
        destination=module_output_uri(
            module_number
        ),
        output_name="module-artifacts",
        s3_upload_mode="EndOfJob",
    )


# =============================================================================
# MODULE 01
# =============================================================================

step_01 = ProcessingStep(
    name="Model1Module01DataImport",
    processor=create_processor(
        "01",
        "01_data_import_and_preprocessing.R",
    ),
    inputs=[
        reference_data_input(),
    ],
    outputs=[
        module_artifacts_output("01"),
    ],
)


# =============================================================================
# MODULE 02
# =============================================================================

step_02 = ProcessingStep(
    name="Model1Module02TrafficLocations",
    processor=create_processor(
        "02",
        "02_available_traffic_locations.R",
    ),
    inputs=[
        reference_data_input(),
        upstream_artifacts_input(step_01),
    ],
    outputs=[
        module_artifacts_output("02"),
    ],
)


# =============================================================================
# MODULE 03
# =============================================================================

step_03 = ProcessingStep(
    name="Model1Module03TransactionConverter",
    processor=create_processor(
        "03",
        "03_transaction_converter_preprocessing.R",
    ),
    inputs=[
        reference_data_input(),
        upstream_artifacts_input(step_02),
    ],
    outputs=[
        module_artifacts_output("03"),
    ],
)


# =============================================================================
# MODULE 04
# =============================================================================

step_04 = ProcessingStep(
    name="Model1Module04StoreDayCalendar",
    processor=create_processor(
        "04",
        "04_complete_store_day_calendar.R",
    ),
    inputs=[
        reference_data_input(),
        upstream_artifacts_input(step_03),
    ],
    outputs=[
        module_artifacts_output("04"),
    ],
)


# =============================================================================
# MODULE 05
# =============================================================================

step_05 = ProcessingStep(
    name="Model1Module05FeatureCheckpoint",
    processor=create_processor(
        "05",
        "05_traffic_feature_checkpoint.R",
    ),
    inputs=[
        reference_data_input(),
        upstream_artifacts_input(step_04),
    ],
    outputs=[
        module_artifacts_output("05"),
    ],
)


# =============================================================================
# MODULE 06
# =============================================================================

step_06 = ProcessingStep(
    name="Model1Module06TrainingData",
    processor=create_processor(
        "06",
        "06_prepare_training_validation.R",
    ),
    inputs=[
        reference_data_input(),
        upstream_artifacts_input(step_05),
    ],
    outputs=[
        module_artifacts_output("06"),
    ],
)


# =============================================================================
# MODULE 07
# =============================================================================

step_07 = ProcessingStep(
    name="Model1Module07ModelTraining",
    processor=create_processor(
        "07",
        "07_model_tuning_and_training.R",
    ),
    inputs=[
        reference_data_input(),
        upstream_artifacts_input(step_06),
    ],
    outputs=[
        module_artifacts_output("07"),
    ],
)


# =============================================================================
# MODULE 08
# =============================================================================

step_08 = ProcessingStep(
    name="Model1Module08FinalPrediction",
    processor=create_processor(
        "08",
        "08_model_prediction_and_final_output.R",
    ),
    inputs=[
        reference_data_input(),
        upstream_artifacts_input(step_07),
    ],
    outputs=[
        module_artifacts_output("08"),
    ],
)


# =============================================================================
# MODULE 09: VALIDATION AND CONTROLLED CARRY-FORWARD
#
# These stable Stage 1 paths are uploaded only when Module 09 succeeds:
#
# stage1/models/
#   rds/
#   json/
#   ubj/
#
# stage1/data/
#   final Model 1 CSV
#
# SageMaker uploads Processing outputs only after the job completes
# successfully. Therefore, a failed Module 09 does not publish the
# carry-forward outputs.
# =============================================================================

stage1_models_uri = Join(
    on="/",
    values=[
        stage1_carry_forward_s3_uri,
        "models",
    ],
)

stage1_data_uri = Join(
    on="/",
    values=[
        stage1_carry_forward_s3_uri,
        "data",
    ],
)

stage1_validation_uri = Join(
    on="/",
    values=[
        stage1_carry_forward_s3_uri,
        "validation",
    ],
)

step_09 = ProcessingStep(
    name="Model1Module09Validation",
    processor=create_processor(
        "09",
        "09_model_validation.R",
    ),
    inputs=[
        reference_data_input(),
        upstream_artifacts_input(step_08),
    ],
    outputs=[
        # Keep the Module 09 validation output in the
        # execution-specific pipeline-run location.
        ProcessingOutput(
            source=(
                f"{CONTAINER_OUTPUT_DIR}/validation"
            ),
            destination=Join(
                on="/",
                values=[
                    module_output_uri("09"),
                    "validation",
                ],
            ),
            output_name="validation-results",
            s3_upload_mode="EndOfJob",
        ),

        # Stable carry-forward model files for Daily Run 1.
        ProcessingOutput(
            source=(
                f"{CONTAINER_OUTPUT_DIR}/model"
            ),
            destination=stage1_models_uri,
            output_name="stage1-models",
            s3_upload_mode="EndOfJob",
        ),

        # Stable final Model 1 dataset for Daily Run 1.
        ProcessingOutput(
            source=(
                f"{CONTAINER_OUTPUT_DIR}/data"
            ),
            destination=stage1_data_uri,
            output_name="stage1-data",
            s3_upload_mode="EndOfJob",
        ),

        # Keep the latest validation reports beside
        # the carry-forward artifacts.
        ProcessingOutput(
            source=(
                f"{CONTAINER_OUTPUT_DIR}/validation"
            ),
            destination=stage1_validation_uri,
            output_name="stage1-validation",
            s3_upload_mode="EndOfJob",
        ),
    ],
)


# =============================================================================
# PIPELINE DEFINITION
# =============================================================================

pipeline = Pipeline(
    name=PIPELINE_NAME,
    parameters=[
        docker_image_uri,
        reference_data_s3_uri,
        run_output_root_s3_uri,
        stage1_carry_forward_s3_uri,
        run_mode,
        model_version,
        model_data_start_date,
        model_refresh_cutoff_date,
        processing_instance_type,
        training_sample_size,
        validation_sample_size,
        parallel_workers,
    ],
    steps=[
        step_01,
        step_02,
        step_03,
        step_04,
        step_05,
        step_06,
        step_07,
        step_08,
        step_09,
    ],
    sagemaker_session=sagemaker_session,
)


# =============================================================================
# VALIDATE AND UPSERT
# =============================================================================

pipeline_definition = pipeline.definition()

if not pipeline_definition:
    raise RuntimeError(
        "SageMaker Pipeline definition is empty."
    )

response = pipeline.upsert(
    role_arn=SAGEMAKER_EXECUTION_ROLE_ARN
)

print("PIPELINE CREATED OR UPDATED")
print("Pipeline name:", PIPELINE_NAME)
print("Pipeline ARN:", response["PipelineArn"])
print("Docker image:", DEFAULT_IMAGE_URI)
print(
    "Default instance:",
    DEFAULT_INSTANCE_TYPE,
)
print(
    "Processing volume GB:",
    PROCESSING_VOLUME_SIZE_GB,
)
print(
    "Run output root:",
    DEFAULT_RUN_OUTPUT_ROOT_S3_URI,
)
print(
    "Stage 1 carry-forward root:",
    DEFAULT_STAGE1_CARRY_FORWARD_S3_URI,
)
print(
    "Stage 1 model destination:",
    (
        DEFAULT_STAGE1_CARRY_FORWARD_S3_URI
        + "/models/"
    ),
)
print(
    "Stage 1 data destination:",
    (
        DEFAULT_STAGE1_CARRY_FORWARD_S3_URI
        + "/data/"
    ),
)
