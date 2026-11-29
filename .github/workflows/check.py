work_dir = f"{base}/work/validation"

print("Directory exists:", os.path.isdir(work_dir))

if os.path.isdir(work_dir):
    print(os.listdir(work_dir))
