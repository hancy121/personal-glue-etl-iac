cd ~/SageMaker/stage4-notebooks/stage4_validations

for f in scripts/*.R; do
    echo "===== $f ====="
    wc -l "$f"
    head -n 5 "$f"
done
