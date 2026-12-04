import json
import boto3

from sagemaker.processing import (
    ProcessingInput,
    ProcessingOutput,
    Processor,
)
from sagemaker.workflow.conditions import ConditionEquals
from sagemaker.workflow.condition_step import ConditionStep
from sagemaker.workflow.execution_variables import ExecutionVariables
from sagemaker.workflow.functions import Join, JsonGet
from sagemaker.workflow.pipeline import Pipeline
from sagemaker.workflow.pipeline_context import PipelineSession
from sagemaker.workflow.properties import PropertyFile
from sagemaker.workflow.steps import CacheConfig, ProcessingStep


# =============================================================================
# CONFIGURATION
# =============================================================================

ROLE_ARN = (
    "arn:aws:iam::992382587872:"
    "role/signet-ea-pricing-models-sagemaker-role"
)

REGION = "us-east-2"

IMAGE_URI = (
    "992382587872.dkr.ecr.us-east-2.amazonaws.com/"
    "ea-fleet-analysis-final-traffic:latest"
)

# This definition creates or updates the SageMaker pipeline with this name.
PIPELINE_NAME = "final-traffic-validation-pipeline"

DEFAULT_BUCKET = "analytics-ea-ds-dev"

PROCESSING_INSTANCE_TYPE = "ml.m5.4xlarge"
PROCESSING_VOLUME_GB = 150
PROCESSING_TIMEOUT_SECONDS = 28800

# True:
# - Creates the SageMaker pipeline graph.
# - Does not require the future validation scripts in S3.
# - Validation steps use placeholder commands.
# - Do not execute the pipeline in this mode.
#
# False:
# - Requires the real validation scripts in S3.
# - Validation steps execute the real scripts.
PREVIEW_ONLY = False


# =============================================================================
# S3 LOCATIONS
# =============================================================================

CODE_S3_URI = (
    "s3://analytics-ea-ds-dev/"
    "ELASTICITY/Final_Traffic_Pipeline/Code/"
)

REFERENCE_DATA_S3_URI = (
    "s3://analytics-ea-ds-dev/"
    "ELASTICITY/Traffic_Model_Backfill/datasets/"
)

STAGE2_OUTPUT_S3_URI = (
    "s3://analytics-ea-ds-dev/"
    "ELASTICITY/Imputed_Traffic_Model/rds/"
)

STAGE3_OUTPUT_S3_URI = (
    "s3://analytics-ea-ds-dev/"
    "ELASTICITY/Missing_Days_Imputation/output/output/"
    "traff_tbl_all_w_missing_merch_3.21_w_FY25.csv"
)

PREVIOUS_OUTPUT_S3_URI = (
    "s3://analytics-ea-ds-dev/"
    "ELASTICITY/Imputed_Traffic_Model/"
    "datasets/10-21_Dropoff/"
)

# Separate root for the new pipeline.
RUNS_S3_ROOT = (
    "s3://analytics-ea-ds-dev/"
    "ELASTICITY/Final_Traffic_Pipeline/"
    "s3-modular-validation-runs"
)


# =============================================================================
# REQUIRED STAGE 2 ARTIFACTS
# =============================================================================

STAGE2_REQUIRED_OBJECTS = [
    (
        STAGE2_OUTPUT_S3_URI
        + "official_imputed_model_Q4_2025_update_1.2.26_v2.json"
    ),
    (
        STAGE2_OUTPUT_S3_URI
        + "imputed_traffic_recipe_prep.rds"
    ),
    (
        STAGE2_OUTPUT_S3_URI
        + "transaction_converter_12.09.25.rds"
    ),
]


# =============================================================================
# STAGE 4 MODULES
# =============================================================================

STAGE4_MODULES = [
    (
        "Stage4PackagesAndConfiguration",
        "00_packages_and_configuration.R",
    ),
    (
        "Stage4SetupAndDataImport",
        "01_setup_and_data_import.R.R",
    ),
    (
        "Stage4FeatureEngineeringAndRecipe",
        "02_feature_engineering_and_recipe.R.R",
    ),
    (
        "Stage4ModelScoringAndOutput",
        "03_model_scoring_and_output.R.R",
    ),
    (
        "Stage4CdsIncrementalExport",
        "04_cds_incremental_export.R.R",
    ),
]


# =============================================================================
# FUTURE VALIDATION MODULES
# =============================================================================

VALIDATION_MODULES = {
    "daily": "daily_validation.py",
    "checker": "fiscal_period_checker.py",
    "weekly": "weekly_validation.py",
    "monthly": "monthly_validation.R",
    "yearly": "yoy_validation.py",
}


# =============================================================================
# AWS AND SAGEMAKER SESSION
# =============================================================================

boto_session = boto3.Session(
    region_name=REGION
)

s3_client = boto_session.client(
    "s3"
)

sagemaker_client = boto_session.client(
    "sagemaker"
)

pipeline_session = PipelineSession(
    boto_session=boto_session,
    sagemaker_client=sagemaker_client,
    default_bucket=DEFAULT_BUCKET,
)

cache_config = CacheConfig(
    enable_caching=False
)


# =============================================================================
# S3 HELPERS
# =============================================================================

def split_s3_uri(s3_uri):
    """Split an S3 URI into bucket and key."""

    if not s3_uri.startswith("s3://"):
        raise ValueError(
            f"Invalid S3 URI: {s3_uri}"
        )

    path = s3_uri[len("s3://"):]

    parts = path.split(
        "/",
        1,
    )

    bucket = parts[0]

    key = (
        parts[1]
        if len(parts) > 1
        else ""
    )

    return bucket, key


def validate_s3_object(
    s3_uri,
    description,
):
    """Confirm that a required S3 object exists and is nonempty."""

    bucket, key = split_s3_uri(
        s3_uri
    )

    key = key.rstrip("/")

    if not key:
        raise ValueError(
            f"{description} has no S3 object key."
        )

    response = s3_client.head_object(
        Bucket=bucket,
        Key=key,
    )

    object_size = response.get(
        "ContentLength",
        0,
    )

    if object_size <= 0:
        raise RuntimeError(
            f"{description} is empty: {s3_uri}"
        )

    print(
        f"Validated {description}: "
        f"{s3_uri} "
        f"({object_size:,} bytes)"
    )

    return object_size


def validate_runtime_code():
    """
    Validate Stage 4 modules now.

    Validate future report scripts only when PREVIEW_ONLY is False.
    """

    bucket, prefix = split_s3_uri(
        CODE_S3_URI
    )

    prefix = prefix.rstrip("/")

    required_files = [
        module_file
        for _, module_file in STAGE4_MODULES
    ]

    if not PREVIEW_ONLY:
        required_files.extend(
            VALIDATION_MODULES.values()
        )

    for module_file in required_files:
        object_key = (
            f"{prefix}/{module_file}"
        )

        response = s3_client.head_object(
            Bucket=bucket,
            Key=object_key,
        )

        object_size = response.get(
            "ContentLength",
            0,
        )

        if object_size <= 0:
            raise RuntimeError(
                "Runtime code object is missing or empty: "
                f"s3://{bucket}/{object_key}"
            )

        print(
            "Validated runtime code: "
            f"s3://{bucket}/{object_key} "
            f"({object_size:,} bytes)"
        )

    if PREVIEW_ONLY:
        print(
            "Preview mode: validation scripts are not "
            "required in S3 yet."
        )


def validate_stage2_artifacts():
    """Validate the JSON model, fitted recipe and converter."""

    artifact_sizes = {}

    for s3_uri in STAGE2_REQUIRED_OBJECTS:
        file_name = s3_uri.rsplit(
            "/",
            1,
        )[-1]

        artifact_sizes[file_name] = (
            validate_s3_object(
                s3_uri,
                f"Stage 2 artifact {file_name}",
            )
        )

    minimum_sizes = {
        (
            "official_imputed_model_"
            "Q4_2025_update_1.2.26_v2.json"
        ): 100000,
        "imputed_traffic_recipe_prep.rds": 100000,
        "transaction_converter_12.09.25.rds": 1,
    }

    for file_name, minimum_size in minimum_sizes.items():
        actual_size = artifact_sizes.get(
            file_name,
            0,
        )

        if actual_size < minimum_size:
            raise RuntimeError(
                "Stage 2 artifact is unexpectedly small: "
                f"{file_name}. "
                f"Expected at least {minimum_size:,} bytes, "
                f"found {actual_size:,} bytes."
            )

    return artifact_sizes


print(f"PIPELINE MODE: {'PREVIEW' if PREVIEW_ONLY else 'ACTUAL VALIDATION'}")

# =============================================================================
# VALIDATE REQUIRED S3 OBJECTS
# =============================================================================

validate_runtime_code()

stage2_artifact_sizes = (
    validate_stage2_artifacts()
)

validate_s3_object(
    STAGE3_OUTPUT_S3_URI,
    "Stage 3 final CSV",
)


# =============================================================================
# EXECUTION OUTPUT ROOT
# =============================================================================

execution_root = Join(
    on="/",
    values=[
        RUNS_S3_ROOT,
        ExecutionVariables.PIPELINE_EXECUTION_ID,
    ],
)

validation_reports_root = Join(
    on="/",
    values=[
        execution_root,
        "ValidationReports",
    ],
)


# =============================================================================
# PROCESSOR BUILDER
# =============================================================================

def create_processor(base_job_name):
    """Create one SageMaker processor."""

    return Processor(
        role=ROLE_ARN,
        image_uri=IMAGE_URI,
        instance_count=1,
        instance_type=PROCESSING_INSTANCE_TYPE,
        volume_size_in_gb=PROCESSING_VOLUME_GB,
        max_runtime_in_seconds=PROCESSING_TIMEOUT_SECONDS,
        entrypoint=[
            "bash",
            "-lc",
        ],
        sagemaker_session=pipeline_session,
        base_job_name=base_job_name[:50],
    )


# =============================================================================
# STAGE 4 COMMAND
# =============================================================================

def create_stage4_command(
    module_file,
    previous_step_exists,
):
    """Create the command for one Stage 4 R module."""

    commands = [
        "set -euo pipefail",
        "mkdir -p /opt/ml/processing/output",
    ]

    if previous_step_exists:
        commands.append(
            "cp -a "
            "/opt/ml/processing/input/previous-output/. "
            "/opt/ml/processing/output/"
        )

    commands.extend(
        [
            (
                "cd "
                "/opt/ml/processing/input/"
                "runtime-code/Code"
            ),
            f"Rscript {module_file}",
        ]
    )

    if module_file == "00_packages_and_configuration.R":
        commands.append(
            "touch "
            "/opt/ml/processing/output/"
            "module00_complete.txt"
        )

    command = ";".join(
        commands
    )

    if len(command) > 256:
        raise ValueError(
            f"Command for {module_file} exceeds "
            f"256 characters: {len(command)}"
        )

    return command


# =============================================================================
# STAGE 4 STEP BUILDER
# =============================================================================

def create_stage4_step(
    step_name,
    module_file,
    previous_step=None,
):
    """Create one sequential Stage 4 ProcessingStep."""

    processor = create_processor(
        step_name.lower()
    )

    inputs = [
        ProcessingInput(
            input_name="runtime-code",
            source=CODE_S3_URI,
            destination=(
                "/opt/ml/processing/input/"
                "runtime-code/Code"
            ),
            s3_data_type="S3Prefix",
            s3_input_mode="File",
        ),
        ProcessingInput(
            input_name="reference-data",
            source=REFERENCE_DATA_S3_URI,
            destination=(
                "/opt/ml/processing/input/"
                "reference_data"
            ),
            s3_data_type="S3Prefix",
            s3_input_mode="File",
        ),
        ProcessingInput(
            input_name="stage2-output",
            source=STAGE2_OUTPUT_S3_URI,
            destination=(
                "/opt/ml/processing/input/"
                "stage2_output"
            ),
            s3_data_type="S3Prefix",
            s3_input_mode="File",
        ),
        ProcessingInput(
            input_name="stage3-output",
            source=STAGE3_OUTPUT_S3_URI,
            destination=(
                "/opt/ml/processing/input/"
                "stage3_output"
            ),
            s3_data_type="S3Prefix",
            s3_input_mode="File",
        ),
        ProcessingInput(
            input_name="previous-production",
            source=PREVIOUS_OUTPUT_S3_URI,
            destination=(
                "/opt/ml/processing/input/"
                "previous_output"
            ),
            s3_data_type="S3Prefix",
            s3_input_mode="File",
        ),
    ]

    if previous_step is not None:
        previous_output_uri = (
            previous_step
            .properties
            .ProcessingOutputConfig
            .Outputs["module-output"]
            .S3Output
            .S3Uri
        )

        inputs.append(
            ProcessingInput(
                input_name="previous-output",
                source=previous_output_uri,
                destination=(
                    "/opt/ml/processing/input/"
                    "previous-output"
                ),
                s3_data_type="S3Prefix",
                s3_input_mode="File",
            )
        )

    output_destination = Join(
        on="/",
        values=[
            execution_root,
            step_name,
        ],
    )

    step_args = processor.run(
        inputs=inputs,
        outputs=[
            ProcessingOutput(
                output_name="module-output",
                source=(
                    "/opt/ml/processing/output"
                ),
                destination=output_destination,
            )
        ],
        arguments=[
            create_stage4_command(
                module_file=module_file,
                previous_step_exists=(
                    previous_step is not None
                ),
            )
        ],
    )

    return ProcessingStep(
        name=step_name,
        step_args=step_args,
        cache_config=cache_config,
    )


# =============================================================================
# CREATE STAGE 4 STEPS
# =============================================================================

stage4_steps = []

previous_step = None

for step_name, module_file in STAGE4_MODULES:
    current_step = create_stage4_step(
        step_name=step_name,
        module_file=module_file,
        previous_step=previous_step,
    )

    stage4_steps.append(
        current_step
    )

    previous_step = current_step

stage4_final_step = stage4_steps[-1]

stage4_final_output_uri = (
    stage4_final_step
    .properties
    .ProcessingOutputConfig
    .Outputs["module-output"]
    .S3Output
    .S3Uri
)


# =============================================================================
# VALIDATION COMMAND
# =============================================================================

def create_validation_command(script_file):
    """
    Create a placeholder command in preview mode.

    Create the real script command when preview mode is disabled.
    """

    if PREVIEW_ONLY:
        if script_file == VALIDATION_MODULES["checker"]:
            return (
                "printf "
                "'{\"run_date\":\"PREVIEW\","
                "\"weekly\":false,"
                "\"monthly\":false,"
                "\"yearly\":false}' "
                "> /opt/ml/processing/output/"
                "fiscal_flags.json"
            )

        safe_script_name = (
            script_file
            .replace("'", "")
            .replace('"', "")
        )

        return (
            "printf "
            f"'Preview placeholder for {safe_script_name}\\n' "
            "> /opt/ml/processing/output/"
            "preview.txt"
        )

    if script_file.lower().endswith(".r"):
        return f"Rscript {script_file}"

    return f"python {script_file}"


# =============================================================================
# VALIDATION STEP BUILDER
# =============================================================================

def create_validation_step(
    step_name,
    script_file,
    report_folder,
    use_reference_data=False,
    property_files=None,
):
    """Create a validation step reading the same Stage 4 output."""

    processor = create_processor(
        step_name.lower()
    )

    inputs = [
        ProcessingInput(
            input_name="runtime-code",
            source=CODE_S3_URI,
            destination=(
                "/opt/ml/processing/input/"
                "runtime-code/Code"
            ),
            s3_data_type="S3Prefix",
            s3_input_mode="File",
        ),
        ProcessingInput(
            input_name="stage4-final-output",
            source=stage4_final_output_uri,
            destination=(
                "/opt/ml/processing/input/"
                "stage4_final"
            ),
            s3_data_type="S3Prefix",
            s3_input_mode="File",
        ),
    ]

    if use_reference_data:
        inputs.append(
            ProcessingInput(
                input_name="reference-data",
                source=REFERENCE_DATA_S3_URI,
                destination=(
                    "/opt/ml/processing/input/"
                    "reference_data"
                ),
                s3_data_type="S3Prefix",
                s3_input_mode="File",
            )
        )

    command = ";".join(
        [
            "set -euo pipefail",
            (
                "mkdir -p "
                "/opt/ml/processing/output"
            ),
            (
                "cd "
                "/opt/ml/processing/input/"
                "runtime-code/Code"
            ),
            create_validation_command(
                script_file
            ),
        ]
    )

    if len(command) > 256:
        raise ValueError(
            f"Validation command for {script_file} "
            f"exceeds 256 characters: {len(command)}"
        )

    output_destination = Join(
        on="/",
        values=[
            validation_reports_root,
            report_folder,
        ],
    )

    step_args = processor.run(
        inputs=inputs,
        outputs=[
            ProcessingOutput(
                output_name="validation-output",
                source=(
                    "/opt/ml/processing/output"
                ),
                destination=output_destination,
            )
        ],
        arguments=[
            command
        ],
    )

    return ProcessingStep(
        name=step_name,
        step_args=step_args,
        property_files=(
            property_files or []
        ),
        cache_config=cache_config,
    )


# =============================================================================
# DAILY VALIDATION
# ALWAYS RUNS
# =============================================================================

daily_validation_step = (
    create_validation_step(
        step_name="DailyTrafficValidation",
        script_file=(
            VALIDATION_MODULES["daily"]
        ),
        report_folder="Daily",
    )
)


# =============================================================================
# FISCAL PERIOD CHECKER
# ALWAYS RUNS
# =============================================================================

fiscal_flags_property = PropertyFile(
    name="FiscalReportingFlags",
    output_name="validation-output",
    path="fiscal_flags.json",
)

fiscal_checker_step = (
    create_validation_step(
        step_name="FiscalPeriodChecker",
        script_file=(
            VALIDATION_MODULES["checker"]
        ),
        report_folder="FiscalChecker",
        use_reference_data=True,
        property_files=[
            fiscal_flags_property
        ],
    )
)


# =============================================================================
# CONDITIONAL REPORT PROCESSING STEPS
# =============================================================================

weekly_validation_step = (
    create_validation_step(
        step_name="WeeklyTrafficValidation",
        script_file=(
            VALIDATION_MODULES["weekly"]
        ),
        report_folder="Weekly",
        use_reference_data=True,
    )
)

monthly_validation_step = (
    create_validation_step(
        step_name="MonthlyModelValidation",
        script_file=(
            VALIDATION_MODULES["monthly"]
        ),
        report_folder="Monthly",
        use_reference_data=True,
    )
)

yoy_validation_step = (
    create_validation_step(
        step_name="YearlyYoYValidation",
        script_file=(
            VALIDATION_MODULES["yearly"]
        ),
        report_folder="YoY",
        use_reference_data=True,
    )
)


# =============================================================================
# INDEPENDENT FISCAL CONDITIONS
# =============================================================================

weekly_condition = ConditionStep(
    name="RunWeeklyValidationIfDue",
    conditions=[
        ConditionEquals(
            left=JsonGet(
                step_name=fiscal_checker_step.name,
                property_file=fiscal_flags_property,
                json_path="weekly",
            ),
            right=True,
        )
    ],
    if_steps=[
        weekly_validation_step
    ],
    else_steps=[],
)

monthly_condition = ConditionStep(
    name="RunMonthlyValidationIfDue",
    conditions=[
        ConditionEquals(
            left=JsonGet(
                step_name=fiscal_checker_step.name,
                property_file=fiscal_flags_property,
                json_path="monthly",
            ),
            right=True,
        )
    ],
    if_steps=[
        monthly_validation_step
    ],
    else_steps=[],
)

yearly_condition = ConditionStep(
    name="RunYearlyValidationIfDue",
    conditions=[
        ConditionEquals(
            left=JsonGet(
                step_name=fiscal_checker_step.name,
                property_file=fiscal_flags_property,
                json_path="yearly",
            ),
            right=True,
        )
    ],
    if_steps=[
        yoy_validation_step
    ],
    else_steps=[],
)

# =============================================================================
# EXPLICIT DEPENDENCIES
# =============================================================================

daily_validation_step.add_depends_on(
    [
        stage4_final_step
    ]
)

fiscal_checker_step.add_depends_on(
    [
        stage4_final_step,
        daily_validation_step,
    ]
)

weekly_condition.add_depends_on(
    [
        fiscal_checker_step
    ]
)

monthly_condition.add_depends_on(
    [
        fiscal_checker_step
    ]
)

yearly_condition.add_depends_on(
    [
        fiscal_checker_step
    ]
)


# =============================================================================
# CREATE PIPELINE
# =============================================================================

pipeline_steps = (
    stage4_steps
    + [
        daily_validation_step,
        fiscal_checker_step,
        weekly_condition,
        monthly_condition,
        yearly_condition,
    ]
)

pipeline = Pipeline(
    name=PIPELINE_NAME,
    steps=pipeline_steps,
    sagemaker_session=pipeline_session,
)


# =============================================================================
# GENERATE PIPELINE DEFINITION
# =============================================================================

generated_definition = json.loads(
    pipeline.definition()
)

with open(
    "final_traffic_validation_pipeline_definition.json",
    "w",
    encoding="utf-8",
) as definition_file:
    json.dump(
        generated_definition,
        definition_file,
        indent=2,
    )


# =============================================================================
# DEFINITION VALIDATION
# =============================================================================

definition_text = json.dumps(
    generated_definition
)

required_step_names = [
    step_name
    for step_name, _ in STAGE4_MODULES
] + [
    "DailyTrafficValidation",
    "FiscalPeriodChecker",
    "RunWeeklyValidationIfDue",
    "RunMonthlyValidationIfDue",
    "RunYearlyValidationIfDue",
]

for required_step_name in required_step_names:
    if required_step_name not in definition_text:
        raise RuntimeError(
            "Generated pipeline definition is missing: "
            f"{required_step_name}"
        )

required_paths = [
    CODE_S3_URI,
    REFERENCE_DATA_S3_URI,
    STAGE2_OUTPUT_S3_URI,
    STAGE3_OUTPUT_S3_URI,
    PREVIOUS_OUTPUT_S3_URI,
]

for required_path in required_paths:
    if required_path not in definition_text:
        raise RuntimeError(
            "Generated pipeline definition is missing path: "
            f"{required_path}"
        )

invalid_patterns = [
    "Missing_Days_Imputation/output//",
    "Final_Traffic_Pipeline/s3-modular-runs//",
    "Final_Traffic_Pipeline/s3-modular-validation-runs//",
    "//daily-runs",
    "stage2_shared_model",
]

for invalid_pattern in invalid_patterns:
    if invalid_pattern in definition_text:
        raise RuntimeError(
            "Generated pipeline definition contains "
            "an invalid or obsolete path: "
            f"{invalid_pattern}"
        )


# =============================================================================
# PREVIEW WARNING
# =============================================================================

if PREVIEW_ONLY:
    print("========================================")
    print("PREVIEW MODE")
    print("========================================")
    print(
        "The SageMaker pipeline graph will be created or updated."
    )
    print(
        "The five validation steps currently use placeholder commands."
    )
    print(
        "Do not execute the pipeline until PREVIEW_ONLY is False."
    )
    print("========================================")


# =============================================================================
# CREATE OR UPDATE NEW PIPELINE
# =============================================================================

upsert_response = pipeline.upsert(
    role_arn=ROLE_ARN
)

pipeline_arn = upsert_response.get(
    "PipelineArn"
)

if not pipeline_arn:
    raise RuntimeError(
        "SageMaker pipeline upsert returned no ARN."
    )


# =============================================================================
# VERIFY DEPLOYED PIPELINE
# =============================================================================

deployed_pipeline = (
    sagemaker_client.describe_pipeline(
        PipelineName=PIPELINE_NAME
    )
)

if (
    deployed_pipeline.get(
        "PipelineStatus"
    )
    != "Active"
):
    raise RuntimeError(
        "The deployed validation pipeline is not Active."
    )

deployed_definition = json.loads(
    deployed_pipeline[
        "PipelineDefinition"
    ]
)

deployed_definition_text = json.dumps(
    deployed_definition
)

for required_step_name in required_step_names:
    if required_step_name not in deployed_definition_text:
        raise RuntimeError(
            "Deployed pipeline definition is missing: "
            f"{required_step_name}"
        )

with open(
    "deployed_final_traffic_validation_pipeline_definition.json",
    "w",
    encoding="utf-8",
) as definition_file:
    json.dump(
        deployed_definition,
        definition_file,
        indent=2,
    )


# =============================================================================
# SUMMARY
# =============================================================================

print("========================================")
print("STAGE 4 + VALIDATION PIPELINE CREATED")
print("========================================")

print("Pipeline name:")
print(PIPELINE_NAME)

print("Pipeline ARN:")
print(pipeline_arn)

print("Pipeline status:")
print(
    deployed_pipeline[
        "PipelineStatus"
    ]
)

print("Preview only:")
print(PREVIEW_ONLY)

print("Runtime code:")
print(CODE_S3_URI)

print("Stage 4 output root:")
print(RUNS_S3_ROOT)

print("Validation report root:")
print(validation_reports_root)

print("Stage 2 artifact sizes:")

for file_name, file_size in stage2_artifact_sizes.items():
    print(
        f"  {file_name}: "
        f"{file_size:,} bytes"
    )

print("Top-level pipeline nodes:")

for index, step in enumerate(
    generated_definition.get(
        "Steps",
        [],
    ),
    start=1,
):
    print(
        f"{index:02d}. "
        f"{step['Name']}"
    )

if PREVIEW_ONLY:
    print("========================================")
    print("WARNING")
    print("========================================")
    print(
        "Do not execute this pipeline yet."
    )
    print(
        "Upload the validation scripts, change "
        "PREVIEW_ONLY to False, and rerun this file."
    )
