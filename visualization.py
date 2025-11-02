"""
Visualization Module
Handles all plotting and visualization for emissions analysis
"""
import matplotlib.pyplot as plt
import seaborn as sns
import numpy as np
import pandas as pd
from pathlib import Path
import config


class EmissionsVisualizer:
    """Create visualizations for emissions analysis"""

    def __init__(self, style='darkgrid'):
        """
        Initialize visualizer

        Parameters:
        -----------
        style : str
            Seaborn style to use
        """
        sns.set_style(style)
        self.fig_size = config.PLOT_SETTINGS['figure_size']
        self.dpi = config.PLOT_SETTINGS['dpi']

    def plot_distribution_comparison(self, data, fitted_distributions, x_label='Value',
                                     title='Probability Distribution Comparison',
                                     save_path=None):
        """
        Plot comparison of fitted probability distributions

        Parameters:
        -----------
        data : np.ndarray
            Original data
        fitted_distributions : dict
            Dictionary of fitted distributions from DistributionFitter
        x_label : str
            Label for x-axis
        title : str
            Plot title
        save_path : str or Path, optional
            Path to save figure
        """
        fig, ax = plt.subplots(figsize=self.fig_size)

        x_values = np.sort(data)

        for dist_name, (get_pdf, params) in fitted_distributions.items():
            pdf_values = get_pdf(x_values)
            ax.plot(x_values, pdf_values, label=dist_name.capitalize(), linewidth=2)

        ax.set_title(title, fontsize=config.PLOT_SETTINGS['title_size'])
        ax.set_xlabel(x_label, fontsize=config.PLOT_SETTINGS['font_size'])
        ax.set_ylabel('Density', fontsize=config.PLOT_SETTINGS['font_size'])
        ax.legend(frameon=True, fancybox=True, shadow=True, framealpha=1,
                 prop={"size": config.PLOT_SETTINGS['font_size']})
        ax.grid(True, alpha=0.3)

        plt.tight_layout()

        if save_path:
            plt.savefig(save_path, dpi=self.dpi, bbox_inches='tight')
            print(f"✓ Plot saved to {save_path}")

        return fig, ax

    def plot_cumulative_distribution(self, data, fitted_distributions, x_label='Value',
                                    title='Cumulative Distribution Comparison',
                                    save_path=None):
        """
        Plot comparison of cumulative distributions

        Parameters:
        -----------
        data : np.ndarray
            Original data
        fitted_distributions : dict
            Dictionary of fitted distributions
        x_label : str
            Label for x-axis
        title : str
            Plot title
        save_path : str or Path, optional
            Path to save figure
        """
        fig, ax = plt.subplots(figsize=self.fig_size)

        x_values = np.sort(data)

        for dist_name, (get_cdf, params) in fitted_distributions.items():
            cdf_values = get_cdf(x_values)
            ax.plot(x_values, cdf_values, label=dist_name.capitalize(), linewidth=2)

        ax.set_title(title, fontsize=config.PLOT_SETTINGS['title_size'])
        ax.set_xlabel(x_label, fontsize=config.PLOT_SETTINGS['font_size'])
        ax.set_ylabel('Cumulative Density', fontsize=config.PLOT_SETTINGS['font_size'])
        ax.legend(frameon=True, fancybox=True, shadow=True, framealpha=1,
                 prop={"size": config.PLOT_SETTINGS['font_size']})
        ax.grid(True, alpha=0.3)

        plt.tight_layout()

        if save_path:
            plt.savefig(save_path, dpi=self.dpi, bbox_inches='tight')
            print(f"✓ Plot saved to {save_path}")

        return fig, ax

    def plot_lorenz_curve(self, lorenz_data, title='Lorenz Curve',
                         show_pareto=True, gini=None, save_path=None):
        """
        Plot Lorenz curve with equality line

        Parameters:
        -----------
        lorenz_data : pd.DataFrame
            DataFrame with Lorenz_X and Lorenz_Y columns
        title : str
            Plot title
        show_pareto : bool
            Whether to show 80/20 reference lines
        gini : float, optional
            Gini coefficient to display
        save_path : str or Path, optional
            Path to save figure
        """
        fig, ax = plt.subplots(figsize=self.fig_size)

        # Plot Lorenz curve
        ax.plot(lorenz_data['Lorenz_X'], lorenz_data['Lorenz_Y'],
               label='Lorenz Curve', linewidth=2.5, color='#2E86AB')

        # Plot equality line
        ax.plot([0, 1], [0, 1], 'k--', label='Perfect Equality', linewidth=2, alpha=0.7)

        # Plot 80/20 reference if requested
        if show_pareto:
            ax.plot([0.8, 0.8], [0, 1], 'r:', alpha=0.5, linewidth=1.5)
            ax.plot([0, 1], [0.2, 0.2], 'r:', alpha=0.5, linewidth=1.5)
            ax.plot([0.8], [0.2], 'ro', markersize=8, label='80/20 Point')

        # Fill area between curves
        ax.fill_between(lorenz_data['Lorenz_X'], lorenz_data['Lorenz_Y'],
                       lorenz_data['Lorenz_X'], alpha=0.3, color='#A23B72')

        ax.set_title(title, fontsize=config.PLOT_SETTINGS['title_size'])
        ax.set_xlabel('Cumulative Share of Sources', fontsize=config.PLOT_SETTINGS['font_size'])
        ax.set_ylabel('Cumulative Share of Emissions', fontsize=config.PLOT_SETTINGS['font_size'])

        # Add Gini coefficient if provided
        if gini is not None:
            ax.text(0.05, 0.95, f'Gini Coefficient: {gini:.3f}',
                   transform=ax.transAxes, fontsize=12,
                   verticalalignment='top',
                   bbox=dict(boxstyle='round', facecolor='wheat', alpha=0.5))

        ax.legend(frameon=True, fancybox=True, shadow=True,
                 prop={"size": config.PLOT_SETTINGS['font_size']})
        ax.grid(True, alpha=0.3)
        ax.set_xlim([0, 1])
        ax.set_ylim([0, 1])

        plt.tight_layout()

        if save_path:
            plt.savefig(save_path, dpi=self.dpi, bbox_inches='tight')
            print(f"✓ Plot saved to {save_path}")

        return fig, ax

    def plot_emission_distribution_by_category(self, data, category_column,
                                               emission_column, title=None,
                                               top_n=10, save_path=None):
        """
        Plot emission distribution by category

        Parameters:
        -----------
        data : pd.DataFrame
            Emissions data
        category_column : str
            Column to group by
        emission_column : str
            Column containing emissions
        title : str, optional
            Plot title
        top_n : int
            Number of top categories to show
        save_path : str or Path, optional
            Path to save figure
        """
        fig, (ax1, ax2) = plt.subplots(1, 2, figsize=(self.fig_size[0], self.fig_size[1] * 0.6))

        # Aggregate by category
        category_emissions = data.groupby(category_column)[emission_column].agg(['sum', 'count', 'mean'])
        category_emissions = category_emissions.sort_values('sum', ascending=False).head(top_n)

        # Bar plot of total emissions
        category_emissions['sum'].plot(kind='barh', ax=ax1, color='#2E86AB')
        ax1.set_xlabel('Total Emissions', fontsize=config.PLOT_SETTINGS['font_size'])
        ax1.set_ylabel(category_column, fontsize=config.PLOT_SETTINGS['font_size'])
        ax1.set_title(f'Total Emissions by {category_column}',
                     fontsize=config.PLOT_SETTINGS['font_size'])
        ax1.grid(True, alpha=0.3)

        # Bar plot of source counts
        category_emissions['count'].plot(kind='barh', ax=ax2, color='#A23B72')
        ax2.set_xlabel('Number of Sources', fontsize=config.PLOT_SETTINGS['font_size'])
        ax2.set_ylabel(category_column, fontsize=config.PLOT_SETTINGS['font_size'])
        ax2.set_title(f'Source Count by {category_column}',
                     fontsize=config.PLOT_SETTINGS['font_size'])
        ax2.grid(True, alpha=0.3)

        if title:
            fig.suptitle(title, fontsize=config.PLOT_SETTINGS['title_size'], y=1.02)

        plt.tight_layout()

        if save_path:
            plt.savefig(save_path, dpi=self.dpi, bbox_inches='tight')
            print(f"✓ Plot saved to {save_path}")

        return fig, (ax1, ax2)

    def plot_emission_histogram(self, data, emission_column, bins=30,
                                title='Emission Distribution', log_scale=False,
                                save_path=None):
        """
        Plot histogram of emissions

        Parameters:
        -----------
        data : pd.DataFrame or np.ndarray
            Emissions data
        emission_column : str or None
            Column name if data is DataFrame
        bins : int
            Number of bins
        title : str
            Plot title
        log_scale : bool
            Whether to use log scale
        save_path : str or Path, optional
            Path to save figure
        """
        fig, ax = plt.subplots(figsize=self.fig_size)

        if isinstance(data, pd.DataFrame):
            plot_data = data[emission_column]
        else:
            plot_data = data

        ax.hist(plot_data, bins=bins, alpha=0.7, color='#2E86AB', edgecolor='black')

        ax.set_title(title, fontsize=config.PLOT_SETTINGS['title_size'])
        ax.set_xlabel('Emission Rate', fontsize=config.PLOT_SETTINGS['font_size'])
        ax.set_ylabel('Frequency', fontsize=config.PLOT_SETTINGS['font_size'])

        if log_scale:
            ax.set_yscale('log')
            ax.set_ylabel('Frequency (log scale)', fontsize=config.PLOT_SETTINGS['font_size'])

        ax.grid(True, alpha=0.3)

        plt.tight_layout()

        if save_path:
            plt.savefig(save_path, dpi=self.dpi, bbox_inches='tight')
            print(f"✓ Plot saved to {save_path}")

        return fig, ax

    def plot_box_comparison(self, data, category_column, emission_column,
                           title='Emission Comparison by Category',
                           save_path=None):
        """
        Create box plots comparing emissions across categories

        Parameters:
        -----------
        data : pd.DataFrame
            Emissions data
        category_column : str
            Column to group by
        emission_column : str
            Column containing emissions
        title : str
            Plot title
        save_path : str or Path, optional
            Path to save figure
        """
        fig, ax = plt.subplots(figsize=self.fig_size)

        # Create box plot
        data.boxplot(column=emission_column, by=category_column, ax=ax,
                    patch_artist=True, showfliers=True)

        ax.set_title(title, fontsize=config.PLOT_SETTINGS['title_size'])
        ax.set_xlabel(category_column, fontsize=config.PLOT_SETTINGS['font_size'])
        ax.set_ylabel(emission_column, fontsize=config.PLOT_SETTINGS['font_size'])
        ax.grid(True, alpha=0.3)

        # Remove the automatic title from boxplot
        plt.suptitle('')

        plt.xticks(rotation=45, ha='right')
        plt.tight_layout()

        if save_path:
            plt.savefig(save_path, dpi=self.dpi, bbox_inches='tight')
            print(f"✓ Plot saved to {save_path}")

        return fig, ax

    @staticmethod
    def close_all():
        """Close all open figures"""
        plt.close('all')
