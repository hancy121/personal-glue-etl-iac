
import os
import json
import hashlib
import logging

import boto3
from botocore.exceptions import ClientError
from urllib.parse import unquote_plus

logger = logging.getLogger()
logger.setLevel(logging.INFO)

s3 = boto3.client("s3")
sagemaker = boto3.client("sagemaker")
dynamodb = boto3.resource("dynamodb")

PIPELINE_NAME = os.environ["PIPELINE_NAME"]
INPUT_PREFIX = os.environ["INPUT_PREFIX"]
REQUIRED_FILES = os.environ["REQUIRED_FILES"].split(",")
LOCK_TABLE = os.environ["LOCK_TABLE"]

table = dynamodb.Table(LOCK_TABLE)


def lambda_handler(event, context):

    logger.info("Received event: %s", json.dumps(event))

    detail = event["detail"]

    bucket = detail["bucket"]["name"]
    uploaded_key = unquote_plus(detail["object"]["key"])

    if not uploaded_key.startswith(INPUT_PREFIX):
        return {"status": "IGNORED"}

    logger.info("Checking files in s3://%s/%s", bucket, INPUT_PREFIX)

    file_metadata = {}

    # Check all required files
    for filename in REQUIRED_FILES:

        key = INPUT_PREFIX + filename

        try:
            response = s3.head_object(
                Bucket=bucket,
                Key=key
            )

            file_metadata[filename] = {
                "etag": response["ETag"].strip('"'),
                "version_id": response.get("VersionId", "")
            }

        except ClientError as error:

            code = error.response["Error"]["Code"]

            if code in ("404", "NoSuchKey", "NotFound"):

                logger.info("Waiting for file: %s", filename)

                return {
                    "status": "WAITING",
                    "missing_file": filename
                }

            raise

    logger.info("All three files are available.")

    # Generate a fingerprint for the current file versions
    fingerprint = hashlib.sha256(
        json.dumps(
            file_metadata,
            sort_keys=True
        ).encode()
    ).hexdigest()

    # Prevent duplicate pipeline execution
    try:

        table.put_item(
            Item={
                "batch_id": fingerprint,
                "status": "STARTING"
            },
            ConditionExpression="attribute_not_exists(batch_id)"
        )

    except ClientError as error:

        if error.response["Error"]["Code"] == "ConditionalCheckFailedException":

            logger.info("This batch was already triggered.")

            return {
                "status": "ALREADY_TRIGGERED",
                "batch_id": fingerprint
            }

        raise

    try:

        response = sagemaker.start_pipeline_execution(
            PipelineName=PIPELINE_NAME,
            PipelineExecutionDisplayName="daily-" + fingerprint[:20],
            ClientRequestToken=fingerprint[:36]
        )

        execution_arn = response["PipelineExecutionArn"]

        table.update_item(
            Key={"batch_id": fingerprint},
            UpdateExpression="SET #status = :status, execution_arn = :arn",
            ExpressionAttributeNames={
                "#status": "status"
            },
            ExpressionAttributeValues={
                ":status": "STARTED",
                ":arn": execution_arn
            }
        )

        logger.info("Pipeline execution started: %s", execution_arn)

        return {
            "status": "STARTED",
            "execution_arn": execution_arn
        }

    except Exception:

        logger.exception("Failed to start SageMaker pipeline.")

        table.delete_item(
            Key={"batch_id": fingerprint}
        )

        raise
