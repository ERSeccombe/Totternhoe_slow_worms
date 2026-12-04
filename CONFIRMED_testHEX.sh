#!/bin/bash
#SBATCH --time=1-00:00:00
#SBATCH --mem=40GB
#SBATCH --output=CONFIRMED_testHEX.txt
#SBATCH --job-name=CONF_testHEX_job
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=64
#SBATCH --partition=short
Rscript CONFIRMED_testHEX.R
