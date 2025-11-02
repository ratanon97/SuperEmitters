"""
Statistical Analysis Module
Handles distribution fitting, goodness-of-fit tests, and statistical computations
"""
import numpy as np
import pandas as pd
import scipy.stats as stats
from typing import Dict, List, Tuple
import config


class DistributionFitter:
    """Fits and compares multiple probability distributions to data"""

    DISTRIBUTION_MAP = {
        'weibull': stats.invweibull,
        'gamma': stats.gamma,
        'lognorm': stats.lognorm,
        'loglogistic': stats.fisk
    }

    def __init__(self, data: np.ndarray):
        """
        Initialize the distribution fitter

        Parameters:
        -----------
        data : np.ndarray
            Data to fit distributions to
        """
        self.data = data
        self.fitted_params = {}
        self.log_likelihoods = {}
        self.aic_scores = {}
        self.bic_scores = {}
        self.ks_tests = {}

    def fit_all_distributions(self) -> Dict:
        """
        Fit all configured distributions to the data

        Returns:
        --------
        dict
            Dictionary containing fitted parameters for each distribution
        """
        for dist_name, dist_func in self.DISTRIBUTION_MAP.items():
            try:
                params = dist_func.fit(self.data)
                self.fitted_params[dist_name] = params
                print(f"✓ Fitted {dist_name} distribution")
            except Exception as e:
                print(f"✗ Failed to fit {dist_name}: {str(e)}")

        return self.fitted_params

    def calculate_log_likelihood(self, dist_name: str) -> float:
        """
        Calculate log-likelihood for a fitted distribution

        Parameters:
        -----------
        dist_name : str
            Name of the distribution

        Returns:
        --------
        float
            Log-likelihood value
        """
        if dist_name not in self.fitted_params:
            raise ValueError(f"Distribution '{dist_name}' not fitted yet")

        dist_func = self.DISTRIBUTION_MAP[dist_name]
        params = self.fitted_params[dist_name]
        log_lik = np.sum(dist_func.logpdf(self.data, *params))
        self.log_likelihoods[dist_name] = log_lik
        return log_lik

    def calculate_aic(self, dist_name: str) -> float:
        """
        Calculate Akaike Information Criterion (AIC)

        Parameters:
        -----------
        dist_name : str
            Name of the distribution

        Returns:
        --------
        float
            AIC value (lower is better)
        """
        if dist_name not in self.log_likelihoods:
            self.calculate_log_likelihood(dist_name)

        k = len(self.fitted_params[dist_name])  # Number of parameters
        log_lik = self.log_likelihoods[dist_name]
        aic = 2 * k - 2 * log_lik
        self.aic_scores[dist_name] = aic
        return aic

    def calculate_bic(self, dist_name: str) -> float:
        """
        Calculate Bayesian Information Criterion (BIC)

        Parameters:
        -----------
        dist_name : str
            Name of the distribution

        Returns:
        --------
        float
            BIC value (lower is better)
        """
        if dist_name not in self.log_likelihoods:
            self.calculate_log_likelihood(dist_name)

        k = len(self.fitted_params[dist_name])  # Number of parameters
        n = len(self.data)  # Sample size
        log_lik = self.log_likelihoods[dist_name]
        bic = -2 * log_lik + np.log(n) * k
        self.bic_scores[dist_name] = bic
        return bic

    def perform_ks_test(self, dist_name: str) -> Tuple[float, float]:
        """
        Perform Kolmogorov-Smirnov goodness-of-fit test

        Parameters:
        -----------
        dist_name : str
            Name of the distribution

        Returns:
        --------
        tuple
            (KS statistic, p-value)
        """
        if dist_name not in self.fitted_params:
            raise ValueError(f"Distribution '{dist_name}' not fitted yet")

        dist_func = self.DISTRIBUTION_MAP[dist_name]
        params = self.fitted_params[dist_name]

        # Generate CDF values from the fitted distribution
        ks_stat, p_value = stats.kstest(self.data, lambda x: dist_func.cdf(x, *params))
        self.ks_tests[dist_name] = {'statistic': ks_stat, 'p_value': p_value}
        return ks_stat, p_value

    def calculate_all_metrics(self) -> pd.DataFrame:
        """
        Calculate all goodness-of-fit metrics for all distributions

        Returns:
        --------
        pd.DataFrame
            DataFrame containing all metrics for comparison
        """
        results = []

        for dist_name in self.fitted_params.keys():
            log_lik = self.calculate_log_likelihood(dist_name)
            aic = self.calculate_aic(dist_name)
            bic = self.calculate_bic(dist_name)
            ks_stat, ks_pval = self.perform_ks_test(dist_name)

            results.append({
                'Distribution': dist_name,
                'Log-Likelihood': log_lik,
                'AIC': aic,
                'BIC': bic,
                'KS_Statistic': ks_stat,
                'KS_P_Value': ks_pval,
                'Num_Parameters': len(self.fitted_params[dist_name])
            })

        df = pd.DataFrame(results)
        df = df.sort_values('AIC')  # Sort by AIC (lower is better)
        return df

    def get_best_distribution(self, criterion='AIC') -> str:
        """
        Get the best fitting distribution based on specified criterion

        Parameters:
        -----------
        criterion : str, default='AIC'
            Criterion to use ('AIC' or 'BIC')

        Returns:
        --------
        str
            Name of the best fitting distribution
        """
        if criterion == 'AIC':
            if not self.aic_scores:
                for dist_name in self.fitted_params.keys():
                    self.calculate_aic(dist_name)
            return min(self.aic_scores, key=self.aic_scores.get)
        elif criterion == 'BIC':
            if not self.bic_scores:
                for dist_name in self.fitted_params.keys():
                    self.calculate_bic(dist_name)
            return min(self.bic_scores, key=self.bic_scores.get)
        else:
            raise ValueError("Criterion must be 'AIC' or 'BIC'")

    def get_pdf_values(self, dist_name: str, x_values: np.ndarray = None) -> np.ndarray:
        """
        Get probability density function values for plotting

        Parameters:
        -----------
        dist_name : str
            Name of the distribution
        x_values : np.ndarray, optional
            X values to calculate PDF for. If None, uses data range

        Returns:
        --------
        np.ndarray
            PDF values
        """
        if dist_name not in self.fitted_params:
            raise ValueError(f"Distribution '{dist_name}' not fitted yet")

        if x_values is None:
            x_values = np.sort(self.data)

        dist_func = self.DISTRIBUTION_MAP[dist_name]
        params = self.fitted_params[dist_name]
        return dist_func.pdf(x_values, *params)

    def get_cdf_values(self, dist_name: str, x_values: np.ndarray = None) -> np.ndarray:
        """
        Get cumulative distribution function values for plotting

        Parameters:
        -----------
        dist_name : str
            Name of the distribution
        x_values : np.ndarray, optional
            X values to calculate CDF for. If None, uses data range

        Returns:
        --------
        np.ndarray
            CDF values
        """
        if dist_name not in self.fitted_params:
            raise ValueError(f"Distribution '{dist_name}' not fitted yet")

        if x_values is None:
            x_values = np.sort(self.data)

        dist_func = self.DISTRIBUTION_MAP[dist_name]
        params = self.fitted_params[dist_name]
        return dist_func.cdf(x_values, *params)


class StatisticalSummary:
    """Generate comprehensive statistical summaries"""

    @staticmethod
    def descriptive_stats(data: pd.Series, name: str = "Data") -> pd.DataFrame:
        """
        Calculate comprehensive descriptive statistics

        Parameters:
        -----------
        data : pd.Series
            Data to analyze
        name : str
            Name of the dataset

        Returns:
        --------
        pd.DataFrame
            DataFrame with descriptive statistics
        """
        stats_dict = {
            'Dataset': name,
            'Count': len(data),
            'Mean': data.mean(),
            'Median': data.median(),
            'Mode': data.mode().iloc[0] if len(data.mode()) > 0 else np.nan,
            'Std_Dev': data.std(),
            'Variance': data.var(),
            'Min': data.min(),
            'Max': data.max(),
            'Range': data.max() - data.min(),
            'Q1': data.quantile(0.25),
            'Q3': data.quantile(0.75),
            'IQR': data.quantile(0.75) - data.quantile(0.25),
            'Skewness': data.skew(),
            'Kurtosis': data.kurtosis(),
            'CV': (data.std() / data.mean()) * 100 if data.mean() != 0 else np.nan,  # Coefficient of Variation
            '95th_Percentile': data.quantile(0.95),
            '99th_Percentile': data.quantile(0.99)
        }

        return pd.DataFrame([stats_dict])

    @staticmethod
    def bootstrap_confidence_interval(data: np.ndarray,
                                     statistic=np.mean,
                                     n_iterations: int = None,
                                     confidence_level: float = 0.95) -> Tuple[float, float, float]:
        """
        Calculate bootstrap confidence interval for a statistic

        Parameters:
        -----------
        data : np.ndarray
            Data to bootstrap
        statistic : callable
            Function to calculate statistic (default: mean)
        n_iterations : int
            Number of bootstrap iterations
        confidence_level : float
            Confidence level (default: 0.95 for 95% CI)

        Returns:
        --------
        tuple
            (point estimate, lower bound, upper bound)
        """
        if n_iterations is None:
            n_iterations = config.BOOTSTRAP_ITERATIONS

        bootstrap_statistics = []
        n = len(data)

        for _ in range(n_iterations):
            sample = np.random.choice(data, size=n, replace=True)
            bootstrap_statistics.append(statistic(sample))

        bootstrap_statistics = np.array(bootstrap_statistics)
        point_estimate = statistic(data)
        alpha = 1 - confidence_level
        lower_bound = np.percentile(bootstrap_statistics, alpha / 2 * 100)
        upper_bound = np.percentile(bootstrap_statistics, (1 - alpha / 2) * 100)

        return point_estimate, lower_bound, upper_bound
