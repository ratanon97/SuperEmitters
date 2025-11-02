# SuperEmitters Analysis - Usage Guide

## Quick Start

### Running the Complete Analysis

The simplest way to run the full analysis pipeline:

```bash
python super_emitters_analysis.py
```

This will:
1. Load and analyze EUR data with distribution fitting
2. Analyze GreenPath emissions data
3. Perform Lorenz curve analysis
4. Identify super-emitters
5. Generate visualizations
6. Create a summary report

All outputs will be saved to the `Outputs/` directory.

## Installation

### Requirements

```bash
pip install pandas numpy scipy matplotlib seaborn
```

Or use the requirements file:
```bash
pip install -r requirements.txt
```

### Python Version
- Python 3.7 or higher

## Module-by-Module Usage

### 1. Data Loading

```python
from data_loader import DataLoader

# Initialize loader
loader = DataLoader()

# Load EUR data
eur_data = loader.load_eur_data()
print(f"Loaded {len(eur_data)} EUR records")

# Load GreenPath emissions data
greenpath = loader.load_greenpath_data()
print(f"Loaded {len(greenpath)} emission records")

# Get summary statistics
summary = loader.get_data_summary()
print(summary)
```

### 2. Statistical Distribution Fitting

```python
from statistical_analysis import DistributionFitter
import numpy as np

# Prepare data
data = eur_data['Value'].values

# Fit distributions
fitter = DistributionFitter(data)
fitter.fit_all_distributions()

# Calculate all goodness-of-fit metrics
results = fitter.calculate_all_metrics()
print(results)

# Get best distribution
best = fitter.get_best_distribution(criterion='AIC')
print(f"Best distribution: {best}")

# Get PDF/CDF values for plotting
x_values = np.linspace(data.min(), data.max(), 100)
pdf = fitter.get_pdf_values(best, x_values)
cdf = fitter.get_cdf_values(best, x_values)
```

### 3. Lorenz Curve Analysis

```python
from super_emitter_analysis import LorenzAnalyzer

# Initialize analyzer
analyzer = LorenzAnalyzer(greenpath, 'Emission_Rate_cmd')

# Calculate Lorenz curve
lorenz_data = analyzer.calculate_lorenz_curve()

# Calculate Gini coefficient
gini = analyzer.calculate_gini_coefficient()
print(f"Gini Coefficient: {gini:.4f}")

# Pareto analysis
pareto = analyzer.pareto_analysis()
for emission_pct, info in pareto.items():
    print(f"{emission_pct}: {info['from_top_percent_sources']:.1f}% of sources")

# Identify super-emitters (top 5%)
super_emitters = analyzer.identify_super_emitters(threshold=0.05)

# Analyze by category
by_process = analyzer.analyze_by_category('Process_Block')
print(by_process)
```

### 4. Super-Emitter Characterization

```python
from super_emitter_analysis import SuperEmitterCharacterization

# Initialize characterizer
characterizer = SuperEmitterCharacterization(greenpath, 'Emission_Rate_cmd')

# Characterize top 5% emitters
char = characterizer.characterize_by_threshold(threshold=0.05)
print(f"Top 5% contribute {char['emission_contribution']['percentage']:.1f}% of emissions")

# Compare super-emitters vs regular emitters
comparison = characterizer.compare_super_vs_regular(threshold=0.05)
print(comparison)

# Analyze by source type
by_source = characterizer.analyze_emission_distribution_by_source('Component_Main_Type')
print(by_source.head(10))
```

### 5. Statistical Summary

```python
from statistical_analysis import StatisticalSummary

# Descriptive statistics
stats = StatisticalSummary.descriptive_stats(
    greenpath['Emission_Rate_cmd'],
    name="Emissions"
)
print(stats)

# Bootstrap confidence interval
data_array = greenpath['Emission_Rate_cmd'].values
mean, ci_lower, ci_upper = StatisticalSummary.bootstrap_confidence_interval(
    data_array,
    statistic=np.mean,
    n_iterations=10000,
    confidence_level=0.95
)
print(f"Mean: {mean:.2f}, 95% CI: [{ci_lower:.2f}, {ci_upper:.2f}]")
```

### 6. Visualization

```python
from visualization import EmissionsVisualizer
import config

# Initialize visualizer
viz = EmissionsVisualizer()

# Plot Lorenz curve
viz.plot_lorenz_curve(
    lorenz_data,
    title='Lorenz Curve for Methane Emissions',
    show_pareto=True,
    gini=gini,
    save_path=config.OUTPUT_DIR / 'my_lorenz_curve.png'
)

# Plot emission distribution by category
viz.plot_emission_distribution_by_category(
    greenpath,
    'Process_Block',
    'Emission_Rate_cmd',
    title='Emissions by Process Block',
    top_n=10,
    save_path=config.OUTPUT_DIR / 'emissions_by_process.png'
)

# Plot histogram
viz.plot_emission_histogram(
    greenpath,
    'Emission_Rate_cmd',
    bins=50,
    title='Emission Rate Distribution',
    log_scale=False,
    save_path=config.OUTPUT_DIR / 'emission_histogram.png'
)

# Plot distribution comparison
fitted_dists = {}
for dist_name in fitter.fitted_params.keys():
    fitted_dists[dist_name] = (
        lambda x, d=dist_name: fitter.get_pdf_values(d, x),
        fitter.fitted_params[dist_name]
    )

viz.plot_distribution_comparison(
    data,
    fitted_dists,
    x_label='EUR (Mm³)',
    title='Distribution Comparison',
    save_path=config.OUTPUT_DIR / 'dist_comparison.png'
)
```

## Common Analysis Workflows

### Workflow 1: Identify Super-Emitters in Custom Dataset

```python
import pandas as pd
from super_emitter_analysis import LorenzAnalyzer
from visualization import EmissionsVisualizer

# Load your data
my_data = pd.read_csv('my_emissions_data.csv')

# Analyze
analyzer = LorenzAnalyzer(my_data, 'emission_column_name')
lorenz_data = analyzer.calculate_lorenz_curve()
gini = analyzer.calculate_gini_coefficient()

# Identify top 10% emitters
top_10 = analyzer.identify_super_emitters(threshold=0.10)

# Visualize
viz = EmissionsVisualizer()
viz.plot_lorenz_curve(lorenz_data, gini=gini)
```

### Workflow 2: Compare Multiple Data Segments

```python
from super_emitter_analysis import LorenzAnalyzer

# Analyze different process blocks separately
process_blocks = greenpath['Process_Block'].unique()

results = []
for block in process_blocks:
    block_data = greenpath[greenpath['Process_Block'] == block]
    if len(block_data) > 10:  # Minimum sample size
        analyzer = LorenzAnalyzer(block_data, 'Emission_Rate_cmd')
        analyzer.calculate_lorenz_curve()
        gini = analyzer.calculate_gini_coefficient()
        results.append({
            'Process_Block': block,
            'Gini': gini,
            'N_Sources': len(block_data)
        })

results_df = pd.DataFrame(results).sort_values('Gini', ascending=False)
print(results_df)
```

### Workflow 3: Statistical Comparison of Distributions

```python
from statistical_analysis import DistributionFitter

# Compare EUR distributions from different regions
us_data = eur_data[eur_data['Region'] == 'US']['Value'].values

fitter = DistributionFitter(us_data)
fitter.fit_all_distributions()
results = fitter.calculate_all_metrics()

# Find best fit
best_dist = fitter.get_best_distribution(criterion='BIC')
print(f"Best distribution by BIC: {best_dist}")
print(f"BIC score: {fitter.bic_scores[best_dist]:.2f}")
```

### Workflow 4: Generate Custom Report

```python
from data_loader import DataLoader
from super_emitter_analysis import LorenzAnalyzer, SuperEmitterCharacterization
from statistical_analysis import StatisticalSummary
import config

# Load data
loader = DataLoader()
data = loader.load_greenpath_data()

# Analyze
analyzer = LorenzAnalyzer(data, 'Emission_Rate_cmd')
analyzer.calculate_lorenz_curve()
gini = analyzer.calculate_gini_coefficient()

characterizer = SuperEmitterCharacterization(data, 'Emission_Rate_cmd')
char = characterizer.characterize_by_threshold(threshold=0.05)

stats = StatisticalSummary.descriptive_stats(data['Emission_Rate_cmd'], name="Emissions")

# Generate report
report_path = config.OUTPUT_DIR / 'custom_report.txt'
with open(report_path, 'w') as f:
    f.write("CUSTOM EMISSIONS ANALYSIS REPORT\n")
    f.write("=" * 70 + "\n\n")
    f.write("Descriptive Statistics:\n")
    f.write(stats.T.to_string() + "\n\n")
    f.write(f"Gini Coefficient: {gini:.4f}\n")
    f.write(f"Top 5% Contribution: {char['emission_contribution']['percentage']:.1f}%\n")

print(f"Report saved to {report_path}")
```

## Configuration

### Customizing Paths

Edit `config.py`:

```python
# Use custom data directory
DATA_DIR = Path("/path/to/your/data")

# Use custom output directory
OUTPUT_DIR = Path("/path/to/your/outputs")
```

### Customizing Thresholds

```python
# In config.py
SUPER_EMITTER_THRESHOLDS = {
    'top_5_percent': 0.05,
    'top_10_percent': 0.10,
    'top_20_percent': 0.20,
    'custom_1': 0.15,  # Add custom threshold
    'custom_2': 0.25
}
```

### Customizing Plot Settings

```python
# In config.py
PLOT_SETTINGS = {
    'figure_size': (12, 8),     # Change figure size
    'dpi': 600,                 # Higher resolution
    'style': 'whitegrid',       # Different style
    'font_size': 16,            # Larger fonts
    'title_size': 22
}
```

## Output Files

After running the analysis, you'll find these files in `Outputs/`:

- `EUR_PDF_Comparison.png` - PDF comparison for EUR data
- `EUR_CDF_Comparison.png` - CDF comparison for EUR data
- `Lorenz_Curve_Overall.png` - Overall Lorenz curve
- `Lorenz_Curve_Wellhead.png` - Wellhead-specific Lorenz curve
- `Emissions_by_Process_Block.png` - Emission distribution by process
- `Emissions_by_Facility_Type.png` - Emission distribution by facility
- `Emission_Histogram.png` - Histogram of emission rates
- `SuperEmitters_Analysis_Report.txt` - Text summary report

## Troubleshooting

### Error: File not found

**Problem**: Data files not in expected location

**Solution**: Check that CSV files are in `Spreadsheets/` directory, or update paths in `config.py`

### Error: Module not found

**Problem**: Missing dependencies

**Solution**: Install required packages:
```bash
pip install pandas numpy scipy matplotlib seaborn
```

### Error: Empty plots

**Problem**: Data has missing values or zeros

**Solution**: The data loader automatically filters out invalid values. Check your source data.

### Memory Issues with Large Datasets

**Problem**: Out of memory with very large datasets

**Solution**: Reduce bootstrap iterations in `config.py`:
```python
BOOTSTRAP_ITERATIONS = 1000  # Instead of 10000
```

## Advanced Usage

### Adding Custom Distributions

Edit `statistical_analysis.py`:

```python
import scipy.stats as stats

class DistributionFitter:
    DISTRIBUTION_MAP = {
        'weibull': stats.invweibull,
        'gamma': stats.gamma,
        'lognorm': stats.lognorm,
        'loglogistic': stats.fisk,
        'pareto': stats.pareto,  # Add new distribution
    }
```

### Custom Statistical Tests

```python
from statistical_analysis import StatisticalSummary
import scipy.stats as stats

# Perform t-test between super-emitters and regular emitters
super_emissions = super_emitters['Emission_Rate_cmd']
regular_emissions = regular_emitters['Emission_Rate_cmd']

t_stat, p_value = stats.ttest_ind(super_emissions, regular_emissions)
print(f"T-test: t={t_stat:.3f}, p={p_value:.4f}")
```

## Best Practices

1. **Always validate your data** before analysis
2. **Use appropriate thresholds** for your specific application
3. **Document your assumptions** when generating reports
4. **Save intermediate results** for reproducibility
5. **Version control your config** when making changes

## Example Complete Script

```python
#!/usr/bin/env python
"""
Custom Super-Emitters Analysis
"""
from data_loader import DataLoader
from super_emitter_analysis import LorenzAnalyzer
from visualization import EmissionsVisualizer
import config

def main():
    # Load data
    print("Loading data...")
    loader = DataLoader()
    greenpath = loader.load_greenpath_data()

    # Analyze
    print("Analyzing...")
    analyzer = LorenzAnalyzer(greenpath, 'Emission_Rate_cmd')
    lorenz_data = analyzer.calculate_lorenz_curve()
    gini = analyzer.calculate_gini_coefficient()

    # Identify super-emitters
    print("Identifying super-emitters...")
    super_emitters = analyzer.identify_super_emitters(threshold=0.05)

    # Visualize
    print("Creating visualizations...")
    viz = EmissionsVisualizer()
    viz.plot_lorenz_curve(
        lorenz_data,
        gini=gini,
        save_path=config.OUTPUT_DIR / 'analysis_result.png'
    )

    print(f"Gini: {gini:.4f}")
    print(f"Super-emitters: {len(super_emitters)}")
    print("Done!")

if __name__ == "__main__":
    main()
```

## Further Reading

- See `REFACTORING_GUIDE.md` for details on code improvements
- See individual module docstrings for API documentation
- Refer to original MSc thesis report for methodology background
