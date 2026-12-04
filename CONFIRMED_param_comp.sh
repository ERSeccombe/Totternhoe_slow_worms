#!/bin/bash
#SBATCH --time=0-03:00:00
#SBATCH --mem=100GB
#SBATCH --output=CONFIRMED_openCR_param_comp.txt
#SBATCH --error=CONFIRMED_openCR_param_comp.err
#SBATCH --job-name=CONF_param_comp_job
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=4
#SBATCH --partition=short
Rscript CONFIRMED_openCR_param_comp.R
