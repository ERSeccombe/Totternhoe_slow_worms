#!/bin/bash
#SBATCH --time=1-00:00:00
#SBATCH --mem=100GB
#SBATCH --output=test_params_multi_il.txt
#SBATCH --job-name=test_il_multi_job
#SBATCH --ntasks=4
#SBATCH --cpus-per-task=64
#SBATCH --partition=short
Rscript CONFIRMED_test_params_i.R &
Rscript CONFIRMED_test_params_j.R &
Rscript CONFIRMED_test_params_k.R &
Rscript CONFIRMED_test_params_l.R &
wait
