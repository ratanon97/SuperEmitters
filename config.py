"""
Configuration file for SuperEmitters Analysis
Contains all configurable parameters, paths, and constants
"""
import os
from pathlib import Path

# Base directory - automatically detects the project root
BASE_DIR = Path(__file__).parent.resolve()

# Data directories
DATA_DIR = BASE_DIR / "Spreadsheets"
OUTPUT_DIR = BASE_DIR / "Outputs"
REPORTS_DIR = BASE_DIR / "Reports"

# Create output directory if it doesn't exist
OUTPUT_DIR.mkdir(exist_ok=True)

# Data file paths
EUR_DATA_PATH = DATA_DIR / "US_EUR_Data.csv"
GREENPATH_DATA_PATH = DATA_DIR / "Alberta GreenPath Fugitive Data.csv"
FUGITIVE_EQUIPMENT_PATH = DATA_DIR / "Alberta Fugitive Equipment Leak Data.csv"

# Analysis parameters
SUPER_EMITTER_THRESHOLDS = {
    'top_5_percent': 0.05,
    'top_10_percent': 0.10,
    'top_20_percent': 0.20,
    'pareto_80_20': 0.80  # 80% of emissions from 20% of sources
}

# Distribution types for fitting
DISTRIBUTIONS = [
    'weibull',
    'gamma',
    'lognorm',
    'loglogistic'
]

# Plot settings
PLOT_SETTINGS = {
    'figure_size': (11.7, 8.27),  # A4 size in inches
    'dpi': 300,
    'style': 'darkgrid',
    'font_size': 14,
    'title_size': 20
}

# Statistical test settings
ALPHA = 0.05  # Significance level for statistical tests
BOOTSTRAP_ITERATIONS = 10000  # Number of iterations for bootstrap analysis

# GWP values (Global Warming Potential)
GWP_CH4 = 25  # GWP100 for Methane
GWP_N2O = 298  # GWP100 for Nitrous Oxide

# Conversion factors
CFM_TO_CMM = 0.035315  # Cubic feet per minute to cubic meters per minute
MINUTES_PER_HOUR = 60
MINUTES_PER_DAY = 1440
MMM3_CONVERSION = 1000000  # Million cubic meters conversion
