aws s3 sync "$HOME/SageMaker/stage4-notebooks/stage4_validations" \
"s3://analytics-ea-ds-dev/ELASTICITY/Stage4_Validation/Code/" \
--region us-east-2 \
--exclude ".ipynb_checkpoints/*" \
--exclude "**/.ipynb_checkpoints/*" \
--exclude "*.log" \
--only-show-errors
