#!/bin/bash
#SBATCH --time=1-00:00:00
#SBATCH --mem=40GB
#SBATCH --output=CONFIRMED_testHHN.txt
#SBATCH --job-name=CONFIRMED_testHHN_job
#SBATCH --ntasks=1
#SBATCH --cpus-per-task=64
#SBATCH --partition=short
Rscript CONFIRMED_testHHN.R
