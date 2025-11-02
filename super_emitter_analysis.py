"""
Super-Emitter Analysis Module
Handles Lorenz curve analysis, Gini coefficients, and super-emitter identification
"""
import numpy as np
import pandas as pd
from typing import Dict, Tuple
import config


class LorenzAnalyzer:
    """Analyze emissions using Lorenz curves and identify super-emitters"""

    def __init__(self, data: pd.DataFrame, emission_column: str):
        """
        Initialize Lorenz analyzer

        Parameters:
        -----------
        data : pd.DataFrame
            Emissions data
        emission_column : str
            Name of column containing emission rates
        """
        self.data = data.copy()
        self.emission_column = emission_column
        self.lorenz_data = None
        self.gini_coefficient = None

    def calculate_lorenz_curve(self) -> pd.DataFrame:
        """
        Calculate Lorenz curve coordinates

        Returns:
        --------
        pd.DataFrame
            DataFrame with cumulative population and emission percentages
        """
        # Sort data by emission rate
        sorted_data = self.data.sort_values(by=self.emission_column).reset_index(drop=True)

        # Calculate cumulative emissions
        sorted_data['Cumulative_Emissions'] = sorted_data[self.emission_column].cumsum()
        total_emissions = sorted_data[self.emission_column].sum()
        sorted_data['Lorenz_Y'] = sorted_data['Cumulative_Emissions'] / total_emissions

        # Calculate cumulative population percentage
        n = len(sorted_data)
        sorted_data['Lorenz_X'] = (np.arange(n) + 1) / n

        self.lorenz_data = sorted_data
        return sorted_data

    def calculate_gini_coefficient(self) -> float:
        """
        Calculate Gini coefficient from Lorenz curve

        Returns:
        --------
        float
            Gini coefficient (0 = perfect equality, 1 = perfect inequality)
        """
        if self.lorenz_data is None:
            self.calculate_lorenz_curve()

        # Calculate Gini using trapezoidal rule
        x = self.lorenz_data['Lorenz_X'].values
        y = self.lorenz_data['Lorenz_Y'].values

        # Area under Lorenz curve
        area_under_lorenz = np.trapz(y, x)

        # Area under equality line is 0.5
        # Gini = (Area between equality line and Lorenz curve) / (Area under equality line)
        # = (0.5 - area_under_lorenz) / 0.5
        gini = (0.5 - area_under_lorenz) / 0.5

        self.gini_coefficient = gini
        return gini

    def identify_super_emitters(self, threshold: float = 0.05) -> pd.DataFrame:
        """
        Identify top emitters by threshold

        Parameters:
        -----------
        threshold : float, default=0.05
            Percentage threshold (0.05 = top 5%)

        Returns:
        --------
        pd.DataFrame
            Super-emitters data
        """
        if self.lorenz_data is None:
            self.calculate_lorenz_curve()

        # Calculate rank threshold
        n = len(self.lorenz_data)
        cutoff_rank = int(n * (1 - threshold))

        # Get top emitters
        super_emitters = self.lorenz_data.iloc[cutoff_rank:].copy()

        # Calculate contribution of super-emitters
        super_emitter_emissions = super_emitters[self.emission_column].sum()
        total_emissions = self.lorenz_data[self.emission_column].sum()
        contribution_percentage = (super_emitter_emissions / total_emissions) * 100

        print(f"Top {threshold*100:.0f}% emitters ({len(super_emitters)} sources):")
        print(f"  Contribute {contribution_percentage:.1f}% of total emissions")
        print(f"  Mean emission: {super_emitters[self.emission_column].mean():.2f}")
        print(f"  Median emission: {super_emitters[self.emission_column].median():.2f}")

        return super_emitters

    def pareto_analysis(self) -> Dict:
        """
        Perform Pareto analysis (80/20 rule)

        Returns:
        --------
        dict
            Dictionary with Pareto analysis results
        """
        if self.lorenz_data is None:
            self.calculate_lorenz_curve()

        total_emissions = self.lorenz_data[self.emission_column].sum()

        # Find percentage of sources responsible for different emission percentages
        results = {}

        for emission_pct in [50, 60, 70, 80, 90]:
            target_emissions = total_emissions * (emission_pct / 100)
            cumsum = self.lorenz_data['Cumulative_Emissions']

            # Find the index where cumulative emissions exceed target
            idx = (cumsum >= target_emissions).idxmax()

            # Calculate percentage of sources
            source_pct = ((len(self.lorenz_data) - idx) / len(self.lorenz_data)) * 100

            results[f'{emission_pct}%_emissions'] = {
                'from_top_percent_sources': source_pct,
                'number_of_sources': len(self.lorenz_data) - idx
            }

        return results

    def analyze_by_category(self, category_column: str) -> pd.DataFrame:
        """
        Analyze super-emitters by category

        Parameters:
        -----------
        category_column : str
            Column name to group by

        Returns:
        --------
        pd.DataFrame
            Analysis results by category
        """
        if category_column not in self.data.columns:
            raise ValueError(f"Column '{category_column}' not found in data")

        results = []

        for category in self.data[category_column].unique():
            if pd.isna(category):
                continue

            category_data = self.data[self.data[category_column] == category]

            if len(category_data) > 0:
                analyzer = LorenzAnalyzer(category_data, self.emission_column)
                analyzer.calculate_lorenz_curve()
                gini = analyzer.calculate_gini_coefficient()

                # Get top 5% emitters for this category
                top_5_pct = analyzer.identify_super_emitters(threshold=0.05)

                results.append({
                    'Category': category,
                    'Total_Sources': len(category_data),
                    'Total_Emissions': category_data[self.emission_column].sum(),
                    'Mean_Emission': category_data[self.emission_column].mean(),
                    'Median_Emission': category_data[self.emission_column].median(),
                    'Gini_Coefficient': gini,
                    'Top_5%_Count': len(top_5_pct),
                    'Top_5%_Contribution': (top_5_pct[self.emission_column].sum() /
                                           category_data[self.emission_column].sum()) * 100
                })

        return pd.DataFrame(results).sort_values('Gini_Coefficient', ascending=False)


class SuperEmitterCharacterization:
    """Characterize super-emitters by various attributes"""

    def __init__(self, data: pd.DataFrame, emission_column: str):
        """
        Initialize characterization analyzer

        Parameters:
        -----------
        data : pd.DataFrame
            Emissions data
        emission_column : str
            Name of column containing emission rates
        """
        self.data = data
        self.emission_column = emission_column

    def characterize_by_threshold(self, threshold: float = 0.05) -> Dict:
        """
        Characterize super-emitters based on threshold

        Parameters:
        -----------
        threshold : float
            Percentage threshold for top emitters

        Returns:
        --------
        dict
            Characterization results
        """
        # Sort and identify top emitters
        sorted_data = self.data.sort_values(by=self.emission_column, ascending=False)
        n_super = int(len(sorted_data) * threshold)
        super_emitters = sorted_data.head(n_super)

        characterization = {
            'threshold_percent': threshold * 100,
            'n_super_emitters': n_super,
            'n_total_sources': len(self.data),
            'super_emitter_stats': {
                'mean': super_emitters[self.emission_column].mean(),
                'median': super_emitters[self.emission_column].median(),
                'min': super_emitters[self.emission_column].min(),
                'max': super_emitters[self.emission_column].max(),
                'std': super_emitters[self.emission_column].std()
            },
            'emission_contribution': {
                'super_emitter_total': super_emitters[self.emission_column].sum(),
                'overall_total': self.data[self.emission_column].sum(),
                'percentage': (super_emitters[self.emission_column].sum() /
                             self.data[self.emission_column].sum()) * 100
            }
        }

        return characterization

    def compare_super_vs_regular(self, threshold: float = 0.05) -> pd.DataFrame:
        """
        Compare super-emitters vs regular emitters

        Parameters:
        -----------
        threshold : float
            Percentage threshold for top emitters

        Returns:
        --------
        pd.DataFrame
            Comparison statistics
        """
        sorted_data = self.data.sort_values(by=self.emission_column, ascending=False)
        n_super = int(len(sorted_data) * threshold)

        super_emitters = sorted_data.head(n_super)
        regular_emitters = sorted_data.tail(len(sorted_data) - n_super)

        comparison = pd.DataFrame([
            {
                'Category': 'Super-Emitters',
                'Count': len(super_emitters),
                'Percentage': (len(super_emitters) / len(self.data)) * 100,
                'Total_Emissions': super_emitters[self.emission_column].sum(),
                'Mean': super_emitters[self.emission_column].mean(),
                'Median': super_emitters[self.emission_column].median(),
                'Std': super_emitters[self.emission_column].std(),
                'Min': super_emitters[self.emission_column].min(),
                'Max': super_emitters[self.emission_column].max()
            },
            {
                'Category': 'Regular Emitters',
                'Count': len(regular_emitters),
                'Percentage': (len(regular_emitters) / len(self.data)) * 100,
                'Total_Emissions': regular_emitters[self.emission_column].sum(),
                'Mean': regular_emitters[self.emission_column].mean(),
                'Median': regular_emitters[self.emission_column].median(),
                'Std': regular_emitters[self.emission_column].std(),
                'Min': regular_emitters[self.emission_column].min(),
                'Max': regular_emitters[self.emission_column].max()
            }
        ])

        return comparison

    def analyze_emission_distribution_by_source(self, source_column: str) -> pd.DataFrame:
        """
        Analyze emission distribution across different source types

        Parameters:
        -----------
        source_column : str
            Column containing source type information

        Returns:
        --------
        pd.DataFrame
            Distribution analysis by source type
        """
        if source_column not in self.data.columns:
            raise ValueError(f"Column '{source_column}' not found in data")

        results = []

        for source in self.data[source_column].unique():
            if pd.isna(source):
                continue

            source_data = self.data[self.data[source_column] == source]
            total_emissions = self.data[self.emission_column].sum()

            results.append({
                'Source_Type': source,
                'Count': len(source_data),
                'Total_Emissions': source_data[self.emission_column].sum(),
                'Percentage_of_Total': (source_data[self.emission_column].sum() / total_emissions) * 100,
                'Mean': source_data[self.emission_column].mean(),
                'Median': source_data[self.emission_column].median(),
                'Max': source_data[self.emission_column].max()
            })

        return pd.DataFrame(results).sort_values('Total_Emissions', ascending=False)
