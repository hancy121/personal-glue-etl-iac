prediction_columns = [
    col for col in columns
    if any(x in col.lower() for x in ["pred", "traffic", "actual"])
]

print(prediction_columns)
