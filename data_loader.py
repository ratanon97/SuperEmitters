"""
Data Loading and Preprocessing Module
Handles loading and initial preprocessing of all data sources
"""
import pandas as pd
import numpy as np
from pathlib import Path
import config


class DataLoader:
    """Handles loading and preprocessing of emissions and EUR data"""

    def __init__(self):
        """Initialize the data loader"""
        self.eur_data = None
        self.greenpath_data = None
        self.fugitive_equipment_data = None

    def load_eur_data(self, file_path=None):
        """
        Load and preprocess EUR (Estimated Ultimate Recovery) data

        Parameters:
        -----------
        file_path : str or Path, optional
            Path to EUR data file. If None, uses default from config

        Returns:
        --------
        pd.DataFrame
            Preprocessed EUR data with additional calculated columns
        """
        if file_path is None:
            file_path = config.EUR_DATA_PATH

        try:
            # Load data
            eur_data = pd.read_csv(file_path)

            # Data validation
            if 'Value' not in eur_data.columns:
                raise ValueError("EUR data must contain 'Value' column")

            # Clean region data
            eur_data.loc[14, 'Region'] = "US"
            eur_data.loc[24, 'Region'] = "US"

            # Calculate additional columns
            eur_data['EUR_m3'] = eur_data['Value'] * config.MMM3_CONVERSION
            eur_data['LN_EUR_m3'] = np.log(eur_data['EUR_m3'])

            # Remove any rows with invalid values
            eur_data = eur_data[eur_data['Value'] > 0].copy()

            self.eur_data = eur_data
            print(f"✓ EUR data loaded successfully: {len(eur_data)} records")
            return eur_data

        except FileNotFoundError:
            raise FileNotFoundError(f"EUR data file not found at {file_path}")
        except Exception as e:
            raise Exception(f"Error loading EUR data: {str(e)}")

    def load_greenpath_data(self, file_path=None):
        """
        Load and preprocess GreenPath fugitive emissions data

        Parameters:
        -----------
        file_path : str or Path, optional
            Path to GreenPath data file. If None, uses default from config

        Returns:
        --------
        pd.DataFrame
            Preprocessed GreenPath emissions data
        """
        if file_path is None:
            file_path = config.GREENPATH_DATA_PATH

        try:
            # Load data
            greenpath = pd.read_csv(file_path)

            # Remove irrelevant columns
            columns_to_drop = ['Province', 'Loc1', 'Loc2']
            greenpath = greenpath.drop(columns=[col for col in columns_to_drop if col in greenpath.columns])

            # Rename columns for clarity
            column_mapping = {
                'Service Area': 'Service_Area',
                'Uniquelocation': 'Unique_Location',
                'Facility Type': 'Facility_Type',
                'Facility Commodity': 'Facility_Commodity',
                'Facility Startup': 'Facility_StartUp',
                'year': 'Year',
                'Process Block': 'Process_Block',
                'Component Main type': 'Component_Main_Type',
                'Component Sub-type': 'Component_Sub_Type',
                'GPE Tag #': 'GPE_Tag',
                'GPE Media #': 'GPE_Media',
                'Emission Description': 'Emission_Description',
                'Emission Type': 'Emission_Type',
                'Camera Distance (ft)': 'Camera_Distance_ft',
                'Status': 'Emission_Status',
                'Created At': 'Created_At',
                'Last Inspected At': 'Last_Inspected_At',
                'HSE Issue': 'HSE_Issue',
                'Service Type Composition': 'Service_Type_Composition',
                'Service Type': 'Service_Type',
                'Measurement Method': 'Measurement_Method',
                'As Found Emission Rate (cfm)': 'Emission_Rate_cfm',
                '%leak': 'Leak_Percentage',
                '% background': 'Background_Percentage',
                'Flow': 'Flow',
                '12 Month Production': '12_Month_Production',
                'Note': 'Extra_Notes'
            }
            greenpath = greenpath.rename(columns=column_mapping)

            # Calculate emission rates in different units
            greenpath['Emission_Rate_cmm'] = greenpath['Emission_Rate_cfm'] * config.CFM_TO_CMM
            greenpath['Emission_Rate_cmh'] = greenpath['Emission_Rate_cmm'] * config.MINUTES_PER_HOUR
            greenpath['Emission_Rate_cmd'] = greenpath['Emission_Rate_cmm'] * config.MINUTES_PER_DAY

            # Standardize facility types
            facility_replacements = {
                "Gas Multiwell Group Battery": "Gas Battery",
                "Gas Multiwell Proration Outside Se Alberta Battery": "Gas Battery",
                "Gas Single-well Battery": "Gas Battery"
            }
            greenpath['Facility_Type'] = greenpath['Facility_Type'].replace(facility_replacements)
            greenpath['Facility_Type'] = pd.Categorical(greenpath['Facility_Type'])

            # Remove rows with missing emission rates
            greenpath = greenpath.dropna(subset=['Emission_Rate_cmd'])
            greenpath = greenpath[greenpath['Emission_Rate_cmd'] > 0].copy()

            self.greenpath_data = greenpath
            print(f"✓ GreenPath data loaded successfully: {len(greenpath)} records")
            return greenpath

        except FileNotFoundError:
            raise FileNotFoundError(f"GreenPath data file not found at {file_path}")
        except Exception as e:
            raise Exception(f"Error loading GreenPath data: {str(e)}")

    def get_data_summary(self):
        """
        Generate summary statistics for all loaded datasets

        Returns:
        --------
        dict
            Dictionary containing summary statistics for each dataset
        """
        summary = {}

        if self.eur_data is not None:
            summary['EUR'] = {
                'count': len(self.eur_data),
                'mean': self.eur_data['Value'].mean(),
                'median': self.eur_data['Value'].median(),
                'std': self.eur_data['Value'].std(),
                'min': self.eur_data['Value'].min(),
                'max': self.eur_data['Value'].max()
            }

        if self.greenpath_data is not None:
            summary['GreenPath'] = {
                'count': len(self.greenpath_data),
                'mean_emission_cmd': self.greenpath_data['Emission_Rate_cmd'].mean(),
                'median_emission_cmd': self.greenpath_data['Emission_Rate_cmd'].median(),
                'std_emission_cmd': self.greenpath_data['Emission_Rate_cmd'].std(),
                'min_emission_cmd': self.greenpath_data['Emission_Rate_cmd'].min(),
                'max_emission_cmd': self.greenpath_data['Emission_Rate_cmd'].max(),
                'facility_types': self.greenpath_data['Facility_Type'].nunique(),
                'process_blocks': self.greenpath_data['Process_Block'].nunique()
            }

        return summary

    def validate_data(self, data, required_columns):
        """
        Validate that data contains required columns

        Parameters:
        -----------
        data : pd.DataFrame
            Data to validate
        required_columns : list
            List of required column names

        Returns:
        --------
        bool
            True if valid, raises ValueError otherwise
        """
        missing_columns = [col for col in required_columns if col not in data.columns]
        if missing_columns:
            raise ValueError(f"Missing required columns: {missing_columns}")
        return True
