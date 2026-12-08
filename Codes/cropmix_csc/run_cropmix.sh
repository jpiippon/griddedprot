#!/bin/bash
#SBATCH --account= YOUR PROJECT
#SBATCH --partition=small
#SBATCH --job-name=cropmix
#SBATCH --time=64:00:00
#SBATCH --mem=128G
#SBATCH --cpus-per-task=1
#SBATCH --output= YOUR .out FILE 
#SBATCH --error= YOUR .err FILE
module load r-env/452
Rscript /PATH/cropmix_script.R
