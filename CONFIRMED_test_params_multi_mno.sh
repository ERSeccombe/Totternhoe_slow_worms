#!/bin/bash
#SBATCH --time=1-00:00:00
#SBATCH --mem=100GB
#SBATCH --output=test_params_multi_mno.txt
#SBATCH --job-name=test_mno_multi_job
#SBATCH --ntasks=3
#SBATCH --cpus-per-task=64
#SBATCH --partition=short
Rscript CONFIRMED_test_params_m.R &
Rscript CONFIRMED_test_params_n.R &
Rscript CONFIRMED_test_params_o.R &
wait
