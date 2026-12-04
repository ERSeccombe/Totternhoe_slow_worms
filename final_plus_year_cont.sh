#!/bin/bash
#SBATCH --time=3-00:00:00
#SBATCH --mem=40GB
#SBATCH --output=plus_year_cont.txt
#SBATCH --job-name=plus_year_cont_job
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=64
#SBATCH --partition=long
Rscript final_plus_year_cont.R
