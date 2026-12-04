#!/bin/bash
#SBATCH --time=1-00:00:00
#SBATCH --mem=100GB
#SBATCH --output=test_multi_mask.txt
#SBATCH --job-name=test_mulit_mask_job
#SBATCH --ntasks=4
#SBATCH --cpus-per-task=64
#SBATCH --partition=short
Rscript CONFIRMED_test_m20b100.R &
Rscript CONFIRMED_test_m20b300.R &
Rscript CONFIRMED_test_m25b200.R &
Rscript CONFIRMED_test_m25b300.R

