R_SCRIPT="$HOME/SageMaker/stage3-notebooks/stage3_validations/r-validation-env/bin/Rscript"

"$R_SCRIPT" --version

for file in scripts/*.R; do
    echo "Checking: $file"
    "$R_SCRIPT" -e "parse(file='$file')" >/dev/null || exit 1
done

echo "All Stage 4 R scripts passed syntax validation."
