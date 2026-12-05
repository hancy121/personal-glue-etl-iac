#pipeline code

import json

import boto3

from sagemaker.processing import (
    Processor,
    ProcessingInput,
    ProcessingOutput,
)
from sagemaker.workflow.execution_variables import (
    ExecutionVariables,
)
from sagemaker.workflow.functions import Join
from sagemaker.workflow.pipeline import Pipeline
from sagemaker.workflow.pipeline_context import (
    PipelineSession,
)
from sagemaker.workflow.steps import (
    CacheConfig,
    ProcessingStep,
)


# ==================================================
# CONFIGURATION
# ==================================================

AWS_ACCOUNT_ID = "992382587872"

ROLE_ARN = (
    f"arn:aws:iam::{AWS_ACCOUNT_ID}:"
    "role/signet-ea-pricing-models-sagemaker-role"
)

REGION = "us-east-2"

IMAGE_URI = (
    "992382587872.dkr.ecr.us-east-2.amazonaws.com/"
    "signet-ea-pricing-models-sagemaker-pipeline:latest"
)

PIPELINE_NAME = "traffic-model-yearly-run-1"


# ==================================================
# S3 LOCATIONS
# ==================================================

CODE_S3_URI = (
    "s3://analytics-ea-ds-dev/"
    "ELASTICITY/Traffic_Model_Backfill/Code/"
)

DATASET_S3_URI = (
    "s3://analytics-ea-ds-dev/"
    "ELASTICITY/input_output/"
)

RUNS_S3_ROOT = (
    "s3://analytics-ea-ds-dev/"
    "ELASTICITY/input_output/"
    "Traffic_Model_Backfill/yearly-runs/"
)


# ==================================================
# PROCESSING CONFIGURATION
# ==================================================

INSTANCE_TYPE = "ml.m5.xlarge"

INSTANCE_COUNT = 1

VOLUME_SIZE_GB = 200

MAX_RUNTIME_SECONDS = 43200


# ==================================================
# SAGEMAKER PIPELINE SESSION
# ==================================================

boto_session = boto3.Session(
    region_name=REGION
)

sagemaker_client = boto_session.client(
    "sagemaker"
)

pipeline_session = PipelineSession(
    boto_session=boto_session,
    sagemaker_client=sagemaker_client,
)


# ==================================================
# PIPELINE CACHE
# ==================================================

# Caching is disabled for yearly production runs.
# Every module runs during every pipeline execution.

cache_config = CacheConfig(
    enable_caching=False
)


# ==================================================
# EXECUTION-SPECIFIC S3 ROOT
# ==================================================

# Each pipeline execution writes to:
#
# yearly-runs/<pipeline-execution-id>/

execution_root = Join(
    on="/",
    values=[
        RUNS_S3_ROOT,
        ExecutionVariables.PIPELINE_EXECUTION_ID,
    ],
)


# ==================================================
# MODULE DEFINITIONS
# ==================================================

# SageMaker step names are alphanumeric.
# This avoids invalid pipeline property references.
#
# The R filenames must match the files in the S3
# Code prefix exactly.

modules = [
    (
        "Module00PackagesConfiguration",
        "00_packages_and_configuration.R",
    ),
    (
        "Module01DataImportPreprocessing",
        "01_data_import_and_preprocessing.R",
    ),
    (
        "Module02TrafficLocationsPreprocessing",
        "02_available_traffic_locations_preprocessing.R",
    ),
    (
        "Module03TransactionConverterPreprocessing",
        "03_transaction_converter_preprocessing.R",
    ),
    (
        "Module04StoreDayCalendarPreprocessing",
        "04_complete_store_day_calendar_preprocessing.R",
    ),
    (
        "Module05FeatureEngineering",
        "05_traffic_feature_engineering.R",
    ),
    (
        "Module06TrainingValidationDatasets",
        "06_prep_training_validation_datasets.R",
    ),
    (
        "Module07ModelTuning",
        "07_model_tuning.R",
    ),
    (
        "Module08ModelPrediction",
        "08_model_prediction.R",
    ),
    (
        "Module09ModelValidation",
        "09_model_validation.R",
    ),
]


# ==================================================
# SAFE JOB NAME
# ==================================================

def create_job_name(step_name):
    """
    Convert a PascalCase pipeline step name into a
    lowercase, hyphen-separated processing-job prefix.
    """

    characters = []

    for index, character in enumerate(step_name):
        if (
            character.isupper()
            and index > 0
            and step_name[index - 1].islower()
        ):
            characters.append("-")

        if character.isalnum():
            characters.append(
                character.lower()
            )
        else:
            characters.append("-")

    job_name = "".join(
        characters
    )

    while "--" in job_name:
        job_name = job_name.replace(
            "--",
            "-",
        )

    job_name = job_name.strip("-")

    if not job_name:
        raise ValueError(
            f"Unable to create a processing job name "
            f"from step name: {step_name}"
        )

    return job_name[:50]


# ==================================================
# MODULE COMMAND
# ==================================================

def create_module_command(
    module_file,
    has_previous_output,
):
    """
    Create the bash command for one R module.

    Module 00 begins with a new output directory.

    Module 01 onward copies the preceding module's
    cumulative output into the current output directory
    before executing the next R module.
    """

    if has_previous_output:
        command = (
            "set -euo pipefail;"
            "mkdir -p "
            "/opt/ml/processing/output;"
            "cp -a "
            "/opt/ml/processing/input/previous-output/. "
            "/opt/ml/processing/output/;"
            "cd "
            "/opt/ml/processing/input/runtime-code;"
            f"Rscript {module_file}"
        )
    else:
        command = (
            "set -euo pipefail;"
            "mkdir -p "
            "/opt/ml/processing/output;"
            "cd "
            "/opt/ml/processing/input/runtime-code;"
            f"Rscript {module_file};"
            "touch "
            "/opt/ml/processing/output/"
            "module00_complete.txt"
        )

    if len(command) > 256:
        raise ValueError(
            f"Container command for {module_file} "
            f"exceeds 256 characters: {len(command)}"
        )

    return command


# ==================================================
# MODULE STEP BUILDER
# ==================================================

def create_module_step(
    step_name,
    module_file,
    previous_step=None,
):
    """
    Create one SageMaker ProcessingStep.

    Inputs:
      1. R files from the Code S3 prefix.
      2. Source datasets from the dataset S3 prefix.
      3. Previous module output when applicable.

    Output:
      One cumulative module-output directory.
    """

    if not step_name.isalnum():
        raise ValueError(
            "SageMaker pipeline step names must be "
            f"alphanumeric. Invalid name: {step_name}"
        )

    processor = Processor(
        role=ROLE_ARN,
        image_uri=IMAGE_URI,
        instance_count=INSTANCE_COUNT,
        instance_type=INSTANCE_TYPE,
        volume_size_in_gb=VOLUME_SIZE_GB,
        max_runtime_in_seconds=(
            MAX_RUNTIME_SECONDS
        ),
        entrypoint=[
            "bash",
            "-lc",
        ],
        sagemaker_session=pipeline_session,
        base_job_name=create_job_name(
            step_name
        ),
    )

    processing_inputs = [
        ProcessingInput(
            input_name="runtime-code",
            source=CODE_S3_URI,
            destination=(
                "/opt/ml/processing/input/"
                "runtime-code"
            ),
        ),
        ProcessingInput(
            input_name="datasets",
            source=DATASET_S3_URI,
            destination=(
                "/opt/ml/processing/input/"
                "data"
            ),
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

        processing_inputs.append(
            ProcessingInput(
                input_name="previous-output",
                source=previous_output_uri,
                destination=(
                    "/opt/ml/processing/input/"
                    "previous-output"
                ),
            )
        )

    command = create_module_command(
        module_file=module_file,
        has_previous_output=(
            previous_step is not None
        ),
    )

    output_destination = Join(
        on="/",
        values=[
            execution_root,
            create_job_name(
                step_name
            ),
        ],
    )

    step_arguments = processor.run(
        inputs=processing_inputs,
        outputs=[
            ProcessingOutput(
                output_name="module-output",
                source=(
                    "/opt/ml/processing/output"
                ),
                destination=output_destination,
            ),
        ],
        arguments=[
            command,
        ],
    )

    return ProcessingStep(
        name=step_name,
        step_args=step_arguments,
        cache_config=cache_config,
    )


# ==================================================
# CREATE MODULE 00 THROUGH MODULE 09
# ==================================================

module_steps = []

previous_step = None

for step_name, module_file in modules:
    current_step = create_module_step(
        step_name=step_name,
        module_file=module_file,
        previous_step=previous_step,
    )

    module_steps.append(
        current_step
    )

    previous_step = current_step


# ==================================================
# VALIDATE NUMBER OF STEPS
# ==================================================

expected_module_count = 10

if len(module_steps) != expected_module_count:
    raise ValueError(
        f"Expected {expected_module_count} pipeline "
        f"steps for Modules 00 through 09, but found "
        f"{len(module_steps)}."
    )


# ==================================================
# MODULE REFERENCES
# ==================================================

module00_configuration_step = (
    module_steps[0]
)

module01_data_import_step = (
    module_steps[1]
)

module02_traffic_locations_step = (
    module_steps[2]
)

module03_transaction_converter_step = (
    module_steps[3]
)

module04_calendar_step = (
    module_steps[4]
)

module05_feature_engineering_step = (
    module_steps[5]
)

module06_training_validation_step = (
    module_steps[6]
)

module07_model_tuning_step = (
    module_steps[7]
)

module08_prediction_step = (
    module_steps[8]
)

module09_validation_step = (
    module_steps[9]
)


# ==================================================
# MODULE 08 PREDICTION OUTPUT
# ==================================================

module08_prediction_output_s3_uri = (
    module08_prediction_step
    .properties
    .ProcessingOutputConfig
    .Outputs["module-output"]
    .S3Output
    .S3Uri
)


# ==================================================
# MODULE 09 VALIDATION OUTPUT
# ==================================================

module09_validation_output_s3_uri = (
    module09_validation_step
    .properties
    .ProcessingOutputConfig
    .Outputs["module-output"]
    .S3Output
    .S3Uri
)


# Module 09 produces the final cumulative output.
# Module 09 first copies all Module 08 artifacts and
# then adds the validation reports.

final_output_s3_uri = (
    module09_validation_output_s3_uri
)


# ==================================================
# CREATE PIPELINE
# ==================================================

pipeline = Pipeline(
    name=PIPELINE_NAME,
    steps=module_steps,
    sagemaker_session=pipeline_session,
)


# ==================================================
# GENERATE PIPELINE DEFINITION
# ==================================================

pipeline_definition = (
    pipeline.definition()
)

pipeline_definition_json = json.loads(
    pipeline_definition
)


# ==================================================
# VALIDATE PIPELINE DEFINITION
# ==================================================

defined_steps = (
    pipeline_definition_json.get(
        "Steps",
        [],
    )
)

defined_step_names = [
    step["Name"]
    for step in defined_steps
]

expected_step_names = [
    step_name
    for step_name, _ in modules
]


# Validate module order.

if defined_step_names != expected_step_names:
    raise ValueError(
        "Generated pipeline steps do not match the "
        "configured module order.\n"
        f"Expected: {expected_step_names}\n"
        f"Found: {defined_step_names}"
    )


# Validate step count.

if len(defined_step_names) != (
    expected_module_count
):
    raise ValueError(
        f"The pipeline must contain exactly "
        f"{expected_module_count} steps. "
        f"Found: {len(defined_step_names)}."
    )


# Validate unique step names.

if len(set(defined_step_names)) != len(
    defined_step_names
):
    raise ValueError(
        "The pipeline contains duplicate step names."
    )


# Reject spaces.

step_names_with_spaces = [
    step_name
    for step_name in defined_step_names
    if " " in step_name
]

if step_names_with_spaces:
    raise ValueError(
        "Pipeline step names cannot contain spaces: "
        + ", ".join(
            step_names_with_spaces
        )
    )


# Reject underscores.

step_names_with_underscores = [
    step_name
    for step_name in defined_step_names
    if "_" in step_name
]

if step_names_with_underscores:
    raise ValueError(
        "Pipeline step names cannot contain "
        "underscores: "
        + ", ".join(
            step_names_with_underscores
        )
    )


# Require alphanumeric names.

non_alphanumeric_step_names = [
    step_name
    for step_name in defined_step_names
    if not step_name.isalnum()
]

if non_alphanumeric_step_names:
    raise ValueError(
        "Pipeline step names must be alphanumeric: "
        + ", ".join(
            non_alphanumeric_step_names
        )
    )


# Confirm prediction and validation positions.

if (
    defined_step_names[8] !=
    "Module08ModelPrediction"
):
    raise ValueError(
        "Step 9 must be Module08ModelPrediction, "
        f"but found {defined_step_names[8]}."
    )

if (
    defined_step_names[9] !=
    "Module09ModelValidation"
):
    raise ValueError(
        "The final step must be "
        "Module09ModelValidation, "
        f"but found {defined_step_names[9]}."
    )


# ==================================================
# VALIDATE SEQUENTIAL DEPENDENCIES
# ==================================================

for step_index in range(
    1,
    len(defined_steps),
):
    current_step_definition = (
        defined_steps[step_index]
    )

    current_step_name = (
        defined_step_names[step_index]
    )

    previous_step_name = (
        defined_step_names[
            step_index - 1
        ]
    )

    current_step_definition_text = (
        json.dumps(
            current_step_definition
        )
    )

    if (
        previous_step_name
        not in current_step_definition_text
    ):
        raise ValueError(
            f"{current_step_name} does not reference "
            f"the output of {previous_step_name}."
        )

    if (
        "module-output"
        not in current_step_definition_text
    ):
        raise ValueError(
            f"{current_step_name} does not reference "
            "module-output."
        )


# ==================================================
# VALIDATE PROPERTY REFERENCES
# ==================================================

invalid_property_reference_fragments = [
    "Packages and Configuration",
    "Data Import and Preprocessing",
    "Traffic Locations Preprocessing",
    "Transaction Converter Preprocessing",
    "Store Day Calendar Preprocessing",
    "Feature Engineering",
    "Training and Validating Datasets",
    "Model Tuning",
    "Model Prediction",
    "Model Validation",
]

invalid_fragments_found = [
    fragment
    for fragment in (
        invalid_property_reference_fragments
    )
    if fragment in pipeline_definition
]

if invalid_fragments_found:
    raise ValueError(
        "Pipeline definition contains invalid step "
        "name fragments: "
        + ", ".join(
            invalid_fragments_found
        )
    )


# ==================================================
# VALIDATE MODULE 09 DEPENDENCY
# ==================================================

module09_definition = next(
    step
    for step in defined_steps
    if step["Name"] ==
    "Module09ModelValidation"
)

module09_definition_text = json.dumps(
    module09_definition
)

if (
    "Module08ModelPrediction"
    not in module09_definition_text
):
    raise ValueError(
        "Module09ModelValidation does not reference "
        "Module08ModelPrediction output."
    )

if (
    "module-output"
    not in module09_definition_text
):
    raise ValueError(
        "Module09ModelValidation does not reference "
        "the Module 08 module-output."
    )


# ==================================================
# PRINT VALIDATED DEFINITION SUMMARY
# ==================================================

print("====================================")
print("PIPELINE DEFINITION VALIDATED")
print("====================================")

print("Pipeline name:")
print(PIPELINE_NAME)

print("Pipeline steps:")

for step_index, step_name in enumerate(
    defined_step_names,
    start=1,
):
    print(
        f"  {step_index:02d}. {step_name}"
    )

print("Sequential dependencies:")

for step_index in range(
    1,
    len(defined_step_names),
):
    print(
        f"  {defined_step_names[step_index - 1]} "
        f"-> {defined_step_names[step_index]}"
    )

print("Module 09 dependency:")

print(
    "Module09ModelValidation receives "
    "Module08ModelPrediction output."
)


# ==================================================
# SAVE PIPELINE DEFINITION FILE
# ==================================================

pipeline_definition_file = (
    "traffic_model_yearly_run_1_definition.json"
)

with open(
    pipeline_definition_file,
    "w",
    encoding="utf-8",
) as definition_file:
    json.dump(
        pipeline_definition_json,
        definition_file,
        indent=2,
    )

print("Pipeline definition file:")
print(pipeline_definition_file)


# ==================================================
# CREATE OR UPDATE PIPELINE
# ==================================================

upsert_response = pipeline.upsert(
    role_arn=ROLE_ARN
)


# ==================================================
# VALIDATE UPSERT RESPONSE
# ==================================================

pipeline_arn = upsert_response.get(
    "PipelineArn"
)

if not pipeline_arn:
    raise RuntimeError(
        "SageMaker did not return a PipelineArn "
        "after pipeline.upsert()."
    )

expected_pipeline_arn = (
    f"arn:aws:sagemaker:"
    f"{REGION}:"
    f"{AWS_ACCOUNT_ID}:"
    f"pipeline/{PIPELINE_NAME}"
)

if pipeline_arn != expected_pipeline_arn:
    raise RuntimeError(
        "Unexpected SageMaker pipeline ARN.\n"
        f"Expected: {expected_pipeline_arn}\n"
        f"Returned: {pipeline_arn}"
    )


# ==================================================
# VERIFY PIPELINE THROUGH THE API
# ==================================================

pipeline_description = (
    sagemaker_client.describe_pipeline(
        PipelineName=PIPELINE_NAME
    )
)

deployed_pipeline_name = (
    pipeline_description.get(
        "PipelineName"
    )
)

deployed_pipeline_status = (
    pipeline_description.get(
        "PipelineStatus"
    )
)

deployed_pipeline_role_arn = (
    pipeline_description.get(
        "RoleArn"
    )
)

if deployed_pipeline_name != PIPELINE_NAME:
    raise RuntimeError(
        "The deployed pipeline name does not match.\n"
        f"Expected: {PIPELINE_NAME}\n"
        f"Returned: {deployed_pipeline_name}"
    )

if deployed_pipeline_status != "Active":
    raise RuntimeError(
        "The deployed pipeline is not Active.\n"
        f"Pipeline status: "
        f"{deployed_pipeline_status}"
    )

if deployed_pipeline_role_arn != ROLE_ARN:
    raise RuntimeError(
        "The deployed pipeline uses an unexpected "
        "execution role.\n"
        f"Expected: {ROLE_ARN}\n"
        f"Returned: {deployed_pipeline_role_arn}"
    )


# ==================================================
# PRINT DEPLOYMENT RESULT
# ==================================================

print("====================================")
print("YEARLY PIPELINE CREATED/UPDATED")
print("====================================")

print("Pipeline name:")
print(
    deployed_pipeline_name
)

print("Pipeline ARN:")
print(
    pipeline_arn
)

print("Pipeline status:")
print(
    deployed_pipeline_status
)

print("Pipeline execution role:")
print(
    deployed_pipeline_role_arn
)

print("AWS region:")
print(
    REGION
)

print("Runtime code:")
print(
    CODE_S3_URI
)

print("Dataset input:")
print(
    DATASET_S3_URI
)

print("Execution output root:")
print(
    RUNS_S3_ROOT
)


# ==================================================
# PRINT PIPELINE EXPRESSIONS SAFELY
# ==================================================

# SageMaker PipelineVariable objects cannot be
# printed directly. Use the expr property to display
# the unresolved pipeline expression as JSON.

print("Module 08 prediction output expression:")

print(
    json.dumps(
        module08_prediction_output_s3_uri.expr,
        indent=2,
    )
)

print("Module 09 validation output expression:")

print(
    json.dumps(
        module09_validation_output_s3_uri.expr,
        indent=2,
    )
)

print("Final cumulative output expression:")

print(
    json.dumps(
        final_output_s3_uri.expr,
        indent=2,
    )
)


# ==================================================
# FINAL SUCCESS MESSAGE
# ==================================================

print("====================================")
print("PIPELINE API VERIFICATION PASSED")
print("====================================")

print(
    f"{PIPELINE_NAME} exists and is Active "
    f"in {REGION}."
)
