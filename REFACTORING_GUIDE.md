# SuperEmitters Codebase Refactoring Guide

## Overview

This document outlines the refactoring performed on the SuperEmitters analysis codebase, transforming the original monolithic script into a modular, maintainable, and extensible system.

## What Changed

### Original Structure
- **File**: `MSc Project Master File (Python).py`
- **Lines of Code**: ~258 lines
- **Structure**: Monolithic script with hardcoded paths, no functions
- **Issues**: Code duplication, poor organization, limited reusability

### New Structure
```
SuperEmitters/
├── config.py                      # Configuration and constants
├── data_loader.py                 # Data loading and preprocessing
├── statistical_analysis.py        # Distribution fitting and statistical tests
├── super_emitter_analysis.py      # Lorenz curves and super-emitter identification
├── visualization.py               # All plotting functions
├── super_emitters_analysis.py     # Main analysis pipeline
├── REFACTORING_GUIDE.md          # This file
└── Outputs/                       # Generated outputs
```

## Key Improvements

### 1. Modular Architecture

**Before:**
```python
# Hardcoded file path
os.chdir("/Users/ratanonsuksumrun/Documents/GitHub/SuperEmitters/Spreadsheets")
EUR_Data = pd.read_csv("US_EUR_Data.csv")
# ... inline processing ...
```

**After:**
```python
# Modular approach with configuration
from data_loader import DataLoader
loader = DataLoader()
eur_data = loader.load_eur_data()  # Uses config.EUR_DATA_PATH
```

### 2. Configuration Management

**Before:**
- Hardcoded Mac-specific paths
- Magic numbers throughout code
- No centralized settings

**After:**
```python
# config.py
BASE_DIR = Path(__file__).parent.resolve()  # Platform-independent
DATA_DIR = BASE_DIR / "Spreadsheets"
SUPER_EMITTER_THRESHOLDS = {'top_5_percent': 0.05, ...}
```

### 3. Object-Oriented Design

**Before:**
```python
fwEUR = s.invweibull.fit(EUR_Data["Value"])
# ... separate calculations ...
AIC_Weibull_EUR = 2*len(fwEUR) - 2*MLE_Weibull_EUR
```

**After:**
```python
fitter = DistributionFitter(eur_data['Value'].values)
fitter.fit_all_distributions()
fit_results = fitter.calculate_all_metrics()  # AIC, BIC, KS test all in one
best_dist = fitter.get_best_distribution(criterion='AIC')
```

### 4. Enhanced Statistical Analysis

#### New Features Added:

1. **Gini Coefficient Calculation**
   ```python
   lorenz_analyzer = LorenzAnalyzer(data, 'Emission_Rate_cmd')
   gini = lorenz_analyzer.calculate_gini_coefficient()
   ```

2. **Comprehensive Pareto Analysis**
   ```python
   pareto_results = lorenz_analyzer.pareto_analysis()
   # Shows what % of sources contribute to 50%, 60%, 70%, 80%, 90% of emissions
   ```

3. **Bootstrap Confidence Intervals**
   ```python
   mean_est, ci_lower, ci_upper = StatisticalSummary.bootstrap_confidence_interval(
       data, statistic=np.mean, n_iterations=10000
   )
   ```

4. **Multi-Level Category Analysis**
   ```python
   # Analyze by Process Block, Facility Type, Component Type
   analysis = lorenz_analyzer.analyze_by_category('Process_Block')
   ```

5. **Super-Emitter Characterization**
   ```python
   characterizer = SuperEmitterCharacterization(data, 'Emission_Rate_cmd')
   comparison = characterizer.compare_super_vs_regular(threshold=0.05)
   ```

### 5. Data Validation and Error Handling

**Before:**
- No error handling
- Assumed all data is valid
- Silent failures

**After:**
```python
try:
    eur_data = pd.read_csv(file_path)
    if 'Value' not in eur_data.columns:
        raise ValueError("EUR data must contain 'Value' column")
    # ... validation ...
except FileNotFoundError:
    raise FileNotFoundError(f"EUR data file not found at {file_path}")
```

### 6. Improved Visualization

**Before:**
- Manual matplotlib setup for each plot
- Repetitive code
- Limited customization

**After:**
```python
visualizer = EmissionsVisualizer()
visualizer.plot_lorenz_curve(
    lorenz_data,
    title='Lorenz Curve',
    show_pareto=True,
    gini=gini,
    save_path=config.OUTPUT_DIR / 'Lorenz_Curve.png'
)
```

### 7. Eliminated Code Issues

| Issue | Original | Fixed |
|-------|----------|-------|
| Unused variables | `test = EUR_Data["Value"] * 2` (line 47) | Removed |
| Duplicate code | Wellhead analysis repeated (lines 222-256) | Single function |
| Hardcoded paths | Mac-specific paths | Platform-independent |
| No documentation | Minimal comments | Comprehensive docstrings |

## Statistical Enhancements

### Distribution Fitting
- **Before**: Separate manual calculations for each distribution
- **After**: Unified `DistributionFitter` class with:
  - Automatic fitting of multiple distributions
  - AIC/BIC calculation
  - Kolmogorov-Smirnov tests
  - Best distribution selection

### Lorenz Curve Analysis
- **Before**: Basic Lorenz curve calculation
- **After**: Complete inequality analysis:
  - Lorenz curves
  - Gini coefficients
  - Pareto analysis (80/20 rule)
  - Multi-category comparison
  - Super-emitter contribution analysis

### Statistical Summary
- **Before**: Manual calculation of mean, median, std
- **After**: Comprehensive descriptive statistics:
  - All moments (mean, median, mode, variance, std)
  - Quartiles and IQR
  - Skewness and kurtosis
  - Coefficient of variation
  - Percentiles (95th, 99th)
  - Bootstrap confidence intervals

## Usage Comparison

### Original Usage
```python
# Run entire script - no flexibility
python "MSc Project Master File (Python).py"
# Must edit code to change parameters
# Output mixed with code
```

### New Usage

#### Basic Analysis
```python
from super_emitters_analysis import SuperEmittersAnalysisPipeline

pipeline = SuperEmittersAnalysisPipeline()
pipeline.run_complete_analysis()
```

#### Custom Analysis
```python
# Load data only
from data_loader import DataLoader
loader = DataLoader()
greenpath = loader.load_greenpath_data()

# Run specific analysis
from super_emitter_analysis import LorenzAnalyzer
analyzer = LorenzAnalyzer(greenpath, 'Emission_Rate_cmd')
gini = analyzer.calculate_gini_coefficient()
super_emitters = analyzer.identify_super_emitters(threshold=0.10)  # Top 10%

# Custom visualization
from visualization import EmissionsVisualizer
viz = EmissionsVisualizer()
viz.plot_lorenz_curve(analyzer.lorenz_data, gini=gini)
```

## Configuration Options

All configurable parameters are now in `config.py`:

```python
# Modify thresholds
SUPER_EMITTER_THRESHOLDS = {
    'top_5_percent': 0.05,
    'top_10_percent': 0.10,
    'custom_threshold': 0.15  # Add custom thresholds
}

# Adjust plot settings
PLOT_SETTINGS = {
    'figure_size': (11.7, 8.27),
    'dpi': 300,
    'style': 'darkgrid'
}

# Bootstrap iterations
BOOTSTRAP_ITERATIONS = 10000
```

## Benefits of Refactoring

1. **Maintainability**: Modular code is easier to understand and modify
2. **Reusability**: Functions and classes can be used independently
3. **Testability**: Each module can be unit tested
4. **Extensibility**: Easy to add new distributions, analyses, or visualizations
5. **Portability**: Platform-independent paths work on any OS
6. **Documentation**: Comprehensive docstrings explain all functionality
7. **Error Handling**: Robust error messages help diagnose issues
8. **Reproducibility**: Configuration management ensures consistent results

## Migration Path

To migrate from old code to new:

1. **Install dependencies** (same as before):
   ```bash
   pip install pandas numpy scipy matplotlib seaborn
   ```

2. **Run new analysis**:
   ```bash
   python super_emitters_analysis.py
   ```

3. **Customize if needed**:
   - Edit `config.py` for paths and parameters
   - Use individual modules for custom analysis

## Performance Considerations

- **Speed**: Negligible overhead from modular design
- **Memory**: Similar memory footprint
- **Scalability**: Better suited for larger datasets due to modular design

## Future Enhancements

The refactored structure makes these additions straightforward:

1. **Additional Distributions**: Add to `statistical_analysis.py`
2. **New Analysis Methods**: Extend classes in `super_emitter_analysis.py`
3. **Interactive Visualizations**: Add plotly support to `visualization.py`
4. **Database Integration**: Extend `data_loader.py`
5. **Monte Carlo Simulations**: Add new module
6. **Economic Assessment**: Add new module (from R version)

## Questions or Issues?

Refer to individual module docstrings for detailed API documentation:
```python
help(DistributionFitter)
help(LorenzAnalyzer)
help(EmissionsVisualizer)
```
