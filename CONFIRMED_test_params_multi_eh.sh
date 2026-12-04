#!/bin/bash
#SBATCH --time=1-00:00:00
#SBATCH --mem=100GB
#SBATCH --output=test_params_multi_eh.txt
#SBATCH --job-name=test_eh_multi_job
#SBATCH --ntasks=4
#SBATCH --cpus-per-task=64
#SBATCH --partition=short
Rscript CONFIRMED_test_params_e.R &
Rscript CONFIRMED_test_params_f.R &
Rscript CONFIRMED_test_params_g.R &
Rscript CONFIRMED_test_params_h.R &
wait
