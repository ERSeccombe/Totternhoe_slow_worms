#!/bin/bash
#SBATCH --time=1-00:00:00
#SBATCH --mem=100GB
#SBATCH --output=test_params_multi_ad.txt
#SBATCH --job-name=test_ad_multi_job
#SBATCH --ntasks=4
#SBATCH --cpus-per-task=48
#SBATCH --partition=long

Rscript CONFIRMED_test_params_a.R &
Rscript CONFIRMED_test_params_b.R &
Rscript CONFIRMED_test_params_c.R &
Rscript CONFIRMED_test_params_d.R &

wait
