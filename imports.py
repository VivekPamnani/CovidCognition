import datetime
import functools
import os
import pickle
import sqlite3
import sys

import matplotlib.pyplot as plt
import numpy as np
import pandas as pd
import seaborn as sns
import statsmodels.api as sm
import statsmodels.formula.api as smf
from IPython.display import display
from matplotlib.lines import Line2D
from prettytable import ALL, PLAIN_COLUMNS, PrettyTable
from scipy import stats as sp
from sklearn.metrics import mean_squared_error
from sklearn.model_selection import train_test_split


def makeCamelStr(l: list) -> str:
    return ''.join([_.capitalize() if idx!=0 else _ for idx, _ in enumerate(l)])
    
def remove_bottom_5_and_top_5(ser: pd.Series):
    # * Remove bottom 5% and top 5% of values in a series without affecting index.
    if not (ser.dtype == np.int64 or ser.dtype == np.float64):
        return ser
    bottom = ser[ser < ser.quantile(0.05)]
    top = ser[ser > ser.quantile(0.95)]
    ser = ser.drop(bottom.index)
    ser = ser.drop(top.index)
    return ser  


def remove_outliers(ser: pd.Series, max_z=5):
    # * Remove values farther than 5 standard deviations from the mean.
    if not (ser.dtype == np.int64 or ser.dtype == np.float64):
        return ser
    mean = ser.mean()
    std = ser.std()
    ser = ser[(ser > (mean - max_z * std)) & (ser < (mean + max_z * std))]
    return ser

def remove_outliers_box_whisker(ser: pd.Series):
    # * Remove outliers using the box whisker method.
    if not (ser.dtype == np.int64 or ser.dtype == np.float64):
        return ser
    q1 = ser.quantile(0.25)
    q3 = ser.quantile(0.75)
    iqr = q3 - q1
    ser = ser[(ser > (q1 - 1.5 * iqr)) & (ser < (q3 + 1.5 * iqr))]
    return ser

def fancy_value_counts(ser: pd.Series) -> None:
    """
    Prints the value counts of a series.
    """
    t = PrettyTable(['Value', 'Proportion', 'Count'])
    t.align = 'l'
    # t.set_style(PLAIN_COLUMNS)
    t.border = False
    t.padding_width = 1
    for value in ser.unique():
        cnt = ser.value_counts()[value]
        proportion = ser.value_counts()[value] / len(ser)
        proportion_bar = '=' * int(proportion * 50)
        t.add_row([value, proportion_bar, cnt])
    print(t)