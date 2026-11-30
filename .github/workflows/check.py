cd ~/SageMaker/stage4-notebooks

conda run -n R Rscript -e 'd <- read.csv("data/previous_output/traff_tbl_complete_missing_imputed_merch_pos_3_21_w_FY25.csv"); print(table(d$complete_day_status, useNA="ifany"))'
