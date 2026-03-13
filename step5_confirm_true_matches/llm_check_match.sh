#!/bin/bash
#SBATCH --job-name=company_match
#SBATCH --output=company_match_%j.out
#SBATCH --error=company_match_%j.err
#SBATCH --time=10:00:00
#SBATCH --partition=normal
#SBATCH --gres=gpu:1
#SBATCH --mem=100G
#SBATCH --cpus-per-task=16

module load linux-rocky8-zen2/python/3.11.6-gcc-13.2.0-bqvcvo7
source ~/hf_env/bin/activate

python llm_check_match.py
