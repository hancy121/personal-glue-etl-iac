aws s3 sync \
  "$HOME/SageMaker/Final_Traffic_Pipeline/Code/" \
  "s3://analytics-ea-ds-dev/ELASTICITY/Stage4_Validation/Code/" \
  --region us-east-2


aws s3 ls \
  "s3://analytics-ea-ds-dev/ELASTICITY/Stage4_Validation/Code/" \
  --recursive \
  --human-readable
