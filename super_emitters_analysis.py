"""
SUPER-EMITTERS ANALYSIS - REFACTORED MAIN SCRIPT
Techno-Economic Assessment of Options to Mitigate Super-Emitters in the Natural Gas Supply Chain

Developer: Ratanon Suksumrun CID: 01541619
Course: Advanced Chemical Engineering with Process Systems Engineering
Academic Year: 2018-2019
Email: rs2318@ic.ac.uk
Supervisor: Dr. Adam Hawkes
Co-Supervisors: Dr. Paul Balcombe and Dr. Jasmin Cooper

Python Version - Refactored for modularity and enhanced statistical analysis
"""

import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
from pathlib import Path

# Import custom modules
import config
from data_loader import DataLoader
from statistical_analysis import DistributionFitter, StatisticalSummary
from super_emitter_analysis import LorenzAnalyzer, SuperEmitterCharacterization
from visualization import EmissionsVisualizer


class SuperEmittersAnalysisPipeline:
    """Complete analysis pipeline for super-emitters study"""

    def __init__(self):
        """Initialize the analysis pipeline"""
        self.data_loader = DataLoader()
        self.visualizer = EmissionsVisualizer()
        self.results = {}

        print("=" * 70)
        print("SUPER-EMITTERS ANALYSIS PIPELINE")
        print("=" * 70)

    def run_eur_analysis(self):
        """
        Perform complete EUR data analysis including distribution fitting
        and statistical tests
        """
        print("\n" + "=" * 70)
        print("PHASE 1: EUR DATA ANALYSIS")
        print("=" * 70)

        # Load EUR data
        eur_data = self.data_loader.load_eur_data()

        # Calculate descriptive statistics
        print("\nDescriptive Statistics:")
        stats_summary = StatisticalSummary.descriptive_stats(
            eur_data['Value'], name="EUR Data (Mm3)"
        )
        print(stats_summary.T)

        # Fit probability distributions
        print("\nFitting Probability Distributions...")
        fitter = DistributionFitter(eur_data['Value'].values)
        fitter.fit_all_distributions()

        # Calculate goodness-of-fit metrics
        print("\nGoodness-of-Fit Metrics:")
        fit_results = fitter.calculate_all_metrics()
        print(fit_results.to_string(index=False))

        # Identify best distribution
        best_dist = fitter.get_best_distribution(criterion='AIC')
        print(f"\nBest fitting distribution (AIC): {best_dist.upper()}")

        # Create distribution comparison plots
        print("\nGenerating distribution plots...")

        # PDF plot
        fitted_dists_pdf = {}
        for dist_name in fitter.fitted_params.keys():
            fitted_dists_pdf[dist_name] = (
                lambda x, d=dist_name: fitter.get_pdf_values(d, x),
                fitter.fitted_params[dist_name]
            )

        self.visualizer.plot_distribution_comparison(
            eur_data['Value'].values,
            fitted_dists_pdf,
            x_label='EUR (Mm³)',
            title='Probability Distribution Curves of US EUR Data',
            save_path=config.OUTPUT_DIR / 'EUR_PDF_Comparison.png'
        )

        # CDF plot
        fitted_dists_cdf = {}
        for dist_name in fitter.fitted_params.keys():
            fitted_dists_cdf[dist_name] = (
                lambda x, d=dist_name: fitter.get_cdf_values(d, x),
                fitter.fitted_params[dist_name]
            )

        self.visualizer.plot_cumulative_distribution(
            eur_data['Value'].values,
            fitted_dists_cdf,
            x_label='EUR (Mm³)',
            title='Cumulative Probability Distribution Curves of US EUR Data',
            save_path=config.OUTPUT_DIR / 'EUR_CDF_Comparison.png'
        )

        # Bootstrap confidence interval for mean
        mean_est, ci_lower, ci_upper = StatisticalSummary.bootstrap_confidence_interval(
            eur_data['Value'].values, statistic=np.mean, n_iterations=1000
        )
        print(f"\nBootstrap 95% CI for Mean EUR: [{ci_lower:.2f}, {ci_upper:.2f}]")

        # Store results
        self.results['EUR'] = {
            'data': eur_data,
            'statistics': stats_summary,
            'fit_results': fit_results,
            'best_distribution': best_dist,
            'distribution_fitter': fitter
        }

        print("\n✓ EUR analysis completed")

    def run_greenpath_analysis(self):
        """
        Perform complete GreenPath emissions analysis including Lorenz curves
        and super-emitter identification
        """
        print("\n" + "=" * 70)
        print("PHASE 2: GREENPATH EMISSIONS ANALYSIS")
        print("=" * 70)

        # Load GreenPath data
        greenpath_data = self.data_loader.load_greenpath_data()

        # Overall descriptive statistics
        print("\nOverall Descriptive Statistics:")
        stats_summary = StatisticalSummary.descriptive_stats(
            greenpath_data['Emission_Rate_cmd'],
            name="GreenPath Emissions (m³/day)"
        )
        print(stats_summary.T)

        # Overall Lorenz curve analysis
        print("\n" + "-" * 70)
        print("OVERALL LORENZ CURVE ANALYSIS")
        print("-" * 70)

        lorenz_analyzer = LorenzAnalyzer(greenpath_data, 'Emission_Rate_cmd')
        lorenz_data = lorenz_analyzer.calculate_lorenz_curve()
        gini = lorenz_analyzer.calculate_gini_coefficient()

        print(f"\nGini Coefficient: {gini:.4f}")
        print("(0 = perfect equality, 1 = perfect inequality)")

        # Pareto analysis
        print("\nPareto Analysis:")
        pareto_results = lorenz_analyzer.pareto_analysis()
        for key, value in pareto_results.items():
            print(f"  {key}: {value['from_top_percent_sources']:.1f}% of sources "
                  f"({value['number_of_sources']} sources)")

        # Identify super-emitters at different thresholds
        print("\n" + "-" * 70)
        print("SUPER-EMITTER IDENTIFICATION")
        print("-" * 70)

        for threshold_name, threshold_value in config.SUPER_EMITTER_THRESHOLDS.items():
            if threshold_name != 'pareto_80_20':
                print(f"\n{threshold_name.replace('_', ' ').title()}:")
                super_emitters = lorenz_analyzer.identify_super_emitters(threshold=threshold_value)

        # Characterize super-emitters (top 5%)
        print("\n" + "-" * 70)
        print("SUPER-EMITTER CHARACTERIZATION (Top 5%)")
        print("-" * 70)

        characterizer = SuperEmitterCharacterization(greenpath_data, 'Emission_Rate_cmd')
        characterization = characterizer.characterize_by_threshold(threshold=0.05)

        print(f"\nSuper-Emitter Statistics:")
        for key, value in characterization['super_emitter_stats'].items():
            print(f"  {key.capitalize()}: {value:.2f} m³/day")

        print(f"\nEmission Contribution:")
        print(f"  Super-emitters contribute {characterization['emission_contribution']['percentage']:.1f}% "
              f"of total emissions")

        # Compare super-emitters vs regular emitters
        comparison = characterizer.compare_super_vs_regular(threshold=0.05)
        print("\nSuper-Emitters vs Regular Emitters Comparison:")
        print(comparison.to_string(index=False))

        # Plot Lorenz curve
        self.visualizer.plot_lorenz_curve(
            lorenz_data,
            title='Lorenz Curve - Overall GreenPath Emissions',
            show_pareto=True,
            gini=gini,
            save_path=config.OUTPUT_DIR / 'Lorenz_Curve_Overall.png'
        )

        # Analysis by Process Block
        print("\n" + "-" * 70)
        print("ANALYSIS BY PROCESS BLOCK")
        print("-" * 70)

        process_block_analysis = lorenz_analyzer.analyze_by_category('Process_Block')
        print("\nGini Coefficients by Process Block:")
        print(process_block_analysis[['Category', 'Total_Sources', 'Gini_Coefficient',
                                      'Top_5%_Contribution']].to_string(index=False))

        # Analysis by Facility Type
        print("\n" + "-" * 70)
        print("ANALYSIS BY FACILITY TYPE")
        print("-" * 70)

        facility_analysis = lorenz_analyzer.analyze_by_category('Facility_Type')
        print("\nGini Coefficients by Facility Type:")
        print(facility_analysis[['Category', 'Total_Sources', 'Gini_Coefficient',
                                'Top_5%_Contribution']].to_string(index=False))

        # Analysis by Component Type
        print("\n" + "-" * 70)
        print("EMISSION DISTRIBUTION BY COMPONENT TYPE")
        print("-" * 70)

        component_distribution = characterizer.analyze_emission_distribution_by_source('Component_Main_Type')
        print("\nTop 10 Component Types by Total Emissions:")
        print(component_distribution.head(10)[['Source_Type', 'Count', 'Total_Emissions',
                                               'Percentage_of_Total']].to_string(index=False))

        # Create emission distribution plots
        print("\nGenerating emission distribution plots...")

        self.visualizer.plot_emission_distribution_by_category(
            greenpath_data,
            'Process_Block',
            'Emission_Rate_cmd',
            title='Emissions by Process Block',
            save_path=config.OUTPUT_DIR / 'Emissions_by_Process_Block.png'
        )

        self.visualizer.plot_emission_distribution_by_category(
            greenpath_data,
            'Facility_Type',
            'Emission_Rate_cmd',
            title='Emissions by Facility Type',
            save_path=config.OUTPUT_DIR / 'Emissions_by_Facility_Type.png'
        )

        self.visualizer.plot_emission_histogram(
            greenpath_data,
            'Emission_Rate_cmd',
            bins=50,
            title='Distribution of Emission Rates',
            save_path=config.OUTPUT_DIR / 'Emission_Histogram.png'
        )

        # Store results
        self.results['GreenPath'] = {
            'data': greenpath_data,
            'statistics': stats_summary,
            'gini_coefficient': gini,
            'pareto_analysis': pareto_results,
            'characterization': characterization,
            'process_block_analysis': process_block_analysis,
            'facility_analysis': facility_analysis,
            'component_distribution': component_distribution
        }

        print("\n✓ GreenPath analysis completed")

    def run_wellhead_specific_analysis(self):
        """
        Perform detailed analysis specifically for Wellhead emissions
        """
        print("\n" + "=" * 70)
        print("PHASE 3: WELLHEAD-SPECIFIC ANALYSIS")
        print("=" * 70)

        greenpath_data = self.results['GreenPath']['data']

        # Filter for Wellhead process block
        wellhead_data = greenpath_data[greenpath_data['Process_Block'] == 'Wellhead'].copy()

        print(f"\nWellhead emissions: {len(wellhead_data)} sources")

        # Descriptive statistics
        print("\nWellhead Descriptive Statistics:")
        wh_stats = StatisticalSummary.descriptive_stats(
            wellhead_data['Emission_Rate_cmd'],
            name="Wellhead Emissions (m³/day)"
        )
        print(wh_stats.T)

        # Lorenz curve for wellhead
        wh_lorenz = LorenzAnalyzer(wellhead_data, 'Emission_Rate_cmd')
        wh_lorenz_data = wh_lorenz.calculate_lorenz_curve()
        wh_gini = wh_lorenz.calculate_gini_coefficient()

        print(f"\nWellhead Gini Coefficient: {wh_gini:.4f}")

        # Identify top 5% wellhead super-emitters
        print("\nTop 5% Wellhead Super-Emitters:")
        wh_super_emitters = wh_lorenz.identify_super_emitters(threshold=0.05)

        # Analyze by service type and component type
        if 'Service_Type' in wellhead_data.columns:
            print("\nWellhead Emissions by Service Type:")
            wh_characterizer = SuperEmitterCharacterization(wellhead_data, 'Emission_Rate_cmd')
            service_dist = wh_characterizer.analyze_emission_distribution_by_source('Service_Type')
            print(service_dist.to_string(index=False))

        if 'Component_Main_Type' in wellhead_data.columns:
            print("\nWellhead Emissions by Component Type:")
            component_dist = wh_characterizer.analyze_emission_distribution_by_source('Component_Main_Type')
            print(component_dist.head(10).to_string(index=False))

        # Plot wellhead Lorenz curve
        self.visualizer.plot_lorenz_curve(
            wh_lorenz_data,
            title='Lorenz Curve - Wellhead Emissions',
            show_pareto=True,
            gini=wh_gini,
            save_path=config.OUTPUT_DIR / 'Lorenz_Curve_Wellhead.png'
        )

        # Store results
        self.results['Wellhead'] = {
            'data': wellhead_data,
            'statistics': wh_stats,
            'gini_coefficient': wh_gini,
            'super_emitters': wh_super_emitters
        }

        print("\n✓ Wellhead analysis completed")

    def generate_summary_report(self):
        """
        Generate a comprehensive summary report of all analyses
        """
        print("\n" + "=" * 70)
        print("GENERATING SUMMARY REPORT")
        print("=" * 70)

        report_path = config.OUTPUT_DIR / 'SuperEmitters_Analysis_Report.txt'

        with open(report_path, 'w') as f:
            f.write("=" * 70 + "\n")
            f.write("SUPER-EMITTERS ANALYSIS SUMMARY REPORT\n")
            f.write("=" * 70 + "\n\n")

            # EUR summary
            if 'EUR' in self.results:
                f.write("EUR DATA ANALYSIS\n")
                f.write("-" * 70 + "\n")
                f.write(self.results['EUR']['statistics'].T.to_string())
                f.write(f"\n\nBest Fitting Distribution: {self.results['EUR']['best_distribution'].upper()}\n")
                f.write("\nGoodness-of-Fit Metrics:\n")
                f.write(self.results['EUR']['fit_results'].to_string(index=False))
                f.write("\n\n")

            # GreenPath summary
            if 'GreenPath' in self.results:
                f.write("GREENPATH EMISSIONS ANALYSIS\n")
                f.write("-" * 70 + "\n")
                f.write(self.results['GreenPath']['statistics'].T.to_string())
                f.write(f"\n\nGini Coefficient: {self.results['GreenPath']['gini_coefficient']:.4f}\n")
                f.write("\nTop 5% Super-Emitter Contribution: "
                       f"{self.results['GreenPath']['characterization']['emission_contribution']['percentage']:.1f}%\n")
                f.write("\n\nAnalysis by Process Block:\n")
                f.write(self.results['GreenPath']['process_block_analysis'].to_string(index=False))
                f.write("\n\nAnalysis by Facility Type:\n")
                f.write(self.results['GreenPath']['facility_analysis'].to_string(index=False))
                f.write("\n\n")

            # Wellhead summary
            if 'Wellhead' in self.results:
                f.write("WELLHEAD-SPECIFIC ANALYSIS\n")
                f.write("-" * 70 + "\n")
                f.write(self.results['Wellhead']['statistics'].T.to_string())
                f.write(f"\n\nWellhead Gini Coefficient: {self.results['Wellhead']['gini_coefficient']:.4f}\n")
                f.write("\n\n")

        print(f"\n✓ Summary report saved to: {report_path}")

    def run_complete_analysis(self):
        """
        Run the complete analysis pipeline
        """
        try:
            # Run all analysis phases
            self.run_eur_analysis()
            self.run_greenpath_analysis()
            self.run_wellhead_specific_analysis()
            self.generate_summary_report()

            print("\n" + "=" * 70)
            print("ANALYSIS COMPLETE")
            print("=" * 70)
            print(f"\nAll outputs saved to: {config.OUTPUT_DIR}")
            print("\nGenerated files:")
            for file in sorted(config.OUTPUT_DIR.glob('*')):
                print(f"  - {file.name}")

        except Exception as e:
            print(f"\n✗ Error during analysis: {str(e)}")
            raise

        finally:
            # Clean up plots
            self.visualizer.close_all()


def main():
    """Main execution function"""
    # Create and run analysis pipeline
    pipeline = SuperEmittersAnalysisPipeline()
    pipeline.run_complete_analysis()


if __name__ == "__main__":
    main()
