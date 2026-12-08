#!/bin/bash
set -e

trap 'rm -f temp' EXIT

runghc main.hs

python3 -m venv .venv
source .venv/bin/activate
pip install sympy
python solve.py
