import os

print(os.path.exists(local_model))
print(os.path.getsize(local_model) if os.path.exists(local_model) else "Missing")
