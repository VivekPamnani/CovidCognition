# %%
# Import necessary libraries
import functools
import os
import sys

import numpy as np
import pandas as pd  # to load the dataframe
import seaborn as sns  # to plot the heat maps
from IPython.display import display
from matplotlib import pyplot as plt
from scipy.stats import norm
from sklearn import datasets  # to retrieve the iris Dataset
from sklearn.decomposition import PCA  # to apply PCA
from sklearn.preprocessing import StandardScaler  # to standardize the features

# %%
save = True
# ! 'save' should be assigned before 'sessnum'. Refer PS_preprocess_and_parse.ps1 for context.
sessnum = 2
import argparse, sys
parser=argparse.ArgumentParser()
parser.add_argument('-n', '--num', action='store', help='Choose whether to save the output or print inline.')
args=parser.parse_args()
sessnum = int(args.num)
save = True
folder_path = f"../data_{sessnum}/"
save_path = folder_path + "PCA/"
if not os.path.exists(save_path):
    os.makedirs(save_path)

main_data_file = folder_path + 'final_' + str(sessnum) + '.xlsx'
out_data_file = folder_path + 'final_' + str(sessnum) + '_pca.xlsx'

if save:
    plt.ioff()
    orig_stdout = sys.stdout
    f = open(save_path + 'log.txt', 'w')
    file_stdout = f
    sys.stdout = f

main_data = pd.read_excel(main_data_file)
main_data['STROOP_IE_acc'] = 1 - main_data['STROOP_IE_err']
main_data.head()

# %%
# Remove bottom 5% and top 5% of values in a series without affecting index.
def remove_bottom_5_and_top_5(ser: pd.Series):
    # if not (ser.dtype == np.int64 or ser.dtype == np.float64):
    if ser.dtype not in [np.int64, np.int32, np.float64, np.float32]:
        return ser
    bottom = ser[ser < ser.quantile(0.05)]
    top = ser[ser > ser.quantile(0.95)]
    ser = ser.drop(bottom.index)
    ser = ser.drop(top.index)
    return ser  

# Remove values farther than 5 standard deviations from the mean.
def remove_outliers(ser: pd.Series):
    if not (ser.dtype == np.int64 or ser.dtype == np.float64):
        return ser
    mean = ser.mean()
    std = ser.std()
    ser = ser[(ser > (mean - 5 * std)) & (ser < (mean + 5 * std))]
    return ser

main_data = main_data.apply(lambda s: remove_outliers(s), axis=0)

# %%
measure_lists = {}

measure_lists['overallScoreColumns'] = [
    'participant',
    'STROOP_IE_acc',
    # 'STROOP_rAEI_err',
    'ZEROBACK_dPrime',
    'ONEBACK_dPrime',
    'TWOBACK_dPrime',
    'MST_LDI',
]

measure_lists['nbackScoreColumns'] = [
    'participant',
    'ZEROBACK_dPrime',
    'ONEBACK_dPrime',
    'TWOBACK_dPrime',
]

measure_lists['baseRTColumns'] = [
    'participant',
    'STROOP_avgRT',
    'STROOP_IE_RT',
    'STROOP_rAEI_RT',
    'ZEROBACK_avgRT',
    'ONEBACK_avgRT',
    'TWOBACK_avgRT',
    'MST_testing_avgRT'
]

if(sessnum == 1):
    measure_lists['wellbeingColumns'] = [
        'participant',
        'phq_score',
        'gad_score',
        'panas_pa_score',
        'panas_na_score',
        # 'delirium_score'
    ]
    measure_lists['wellbeingRTColumns'] = [
        'participant',
        'phq_time',
        'gad_time',
        'panas_time',
        'delirium_time'
    ]
    measure_lists['depanxColumns'] = [
        'participant',
        'phq_score',
        'gad_score',
    ]
else:
    measure_lists['wellbeingColumns'] = [
        'participant',
        'phq9_score',
        'gad7_score',
        'panas_pa_score',
        'panas_na_score',
        'stai_t_score',
        'pss_score'
    ]
    measure_lists['wellbeingRTColumns'] = [
        'participant',
        'phq9_time',
        'gad7_time',
        'panas_time',
        'stait5_time',
        'pss_time'
    ]
    measure_lists['depanxColumns'] = [
        'participant',
        'phq9_score',
        'gad7_score',
    ]

# %%
def scaling_decorator(func):
    @functools.wraps(func)
    def wrapper(scoreColumns: list[str], exp_var_thresholds: list[int] = [0.9], n: int = 0, title: str = 'PCA'):
        input_data = main_data[scoreColumns].set_index('participant').dropna(subset=scoreColumns[1:]) # [1:] to exclude participant column
        part_index = input_data.index
        # scaled_data = main_data[scoreColumns[1:]]
        scaler = StandardScaler()
        scaled_data = pd.DataFrame(scaler.fit_transform(input_data), index=part_index, columns=input_data.columns).dropna()
        print("Scaled data shape:", scaled_data.shape)
        return func(scaled_data, part_index, exp_var_thresholds, n, title)
    return wrapper

@scaling_decorator
def doPCA(scaled_data: pd.DataFrame, pca_index: pd.Series, exp_var_thresholds: list[int] = [0.9], n: int = 0, title: str = 'PCA'):
    optimal_n = 0

    pca = PCA(n_components=n) if n != 0 else PCA()
    data_pca = pca.fit_transform(scaled_data)
    data_pca = pd.DataFrame(data_pca, index=pca_index, columns=['PC' + str(i) for i in range(1, data_pca.shape[1]+1)])
    # display(data_pca)

    exp_var_pca = pca.explained_variance_ratio_
    cum_sum_eigenvalues = np.cumsum(exp_var_pca)

    for thres in exp_var_thresholds:
        print('[Threshold = ' + '{:.2f}'.format(thres) + ']', 'optimal n: ', end="")
        for i in range(len(cum_sum_eigenvalues)):
            # print(i+1, cum_sum_eigenvalues[i])
            if(cum_sum_eigenvalues[i] >= thres):
                print(i+1)
                break
    
    plt.bar(range(0,len(exp_var_pca)), exp_var_pca, alpha=0.5, align='center', label='Individual explained variance')
    plt.step(range(0,len(cum_sum_eigenvalues)), cum_sum_eigenvalues, where='mid',label='Cumulative explained variance')
    plt.ylabel('Explained variance ratio')
    plt.xlabel('Principal component index')
    plt.legend(loc='best')
    plt.tight_layout()

    if save:
        plt.savefig(save_path + title + '.png', pad_inches=0.1, dpi=300, format='png')
        plt.close()
    else:
        plt.show()

    return optimal_n, data_pca, pca

# %%
for measure_list in measure_lists:
    print("Measure List: ", measure_list)
    for measure in measure_lists[measure_list]:
        print("Measure: ", measure, "Sum: ", pd.isna(main_data[measure]).sum())
# main_data.dropna
"""
No measures seems to have a NaN value.
"""

# %%
thresholds = [0.8, 0.9, 0.95, 0.99]
_, data_pca, pca = doPCA(measure_lists['overallScoreColumns'], thresholds, title='PCA_OverallScore')
# final_data = pd.concat([main_data, data_pca['PC1']], axis=1)
final_data = (main_data.set_index('participant')
    .join(data_pca['PC1'], on='participant')
    .rename(columns={'PC1': 'CognitiveCompositeScore'})
    .reset_index()
)

# %%
final_data['CognitiveCompositeScore'].describe()
if not save:
    sns.kdeplot(final_data['CognitiveCompositeScore'])

# %%
 # * Convert the component loadings into a dataframe to make it pretty.
overallScoreLoadings = pd.DataFrame(pca.components_, index=['PC' + str(i) for i in range(1, data_pca.shape[1]+1)], columns=measure_lists['overallScoreColumns'][1:])
overallScoreLoadings.to_csv(save_path + 'overallScoreLoadings.csv')
overallScoreLoadings

# %%
thresholds = [0.8, 0.9, 0.95, 0.99]
_, data_pca, pca = doPCA(measure_lists['wellbeingColumns'], thresholds, title='PCA_Wellbeing')
# final_data = pd.concat([main_data, data_pca['PC1']], axis=1)
final_data = (final_data.set_index('participant')
    .join(data_pca['PC1'], on='participant')
    .rename(columns={'PC1': 'MentalCompositeScore'})
    .reset_index()
)

# %%
wellbeingScoreLoadings = pd.DataFrame(pca.components_, index=['PC' + str(i) for i in range(1, data_pca.shape[1]+1)], columns=measure_lists['wellbeingColumns'][1:])
wellbeingScoreLoadings.to_csv(save_path + 'wellbeingScoreLoadings.csv')
wellbeingScoreLoadings

# %%
# Checking if data integrity is maintained.
display(main_data.set_index('participant')[['validation_code']]
    .join(final_data.set_index('participant')[['validation_code']], on='participant', lsuffix='_main', rsuffix='_final')
    .apply(lambda x: x['validation_code_main'] == x['validation_code_final'], axis=1)
    .sum() == final_data.shape[0]
)

# %%
display(
    len(main_data.set_index('participant')[['validation_code']]
        .join(final_data.set_index('participant')[['validation_code']], on='participant', lsuffix='_main', rsuffix='_final', how='inner')
    ) == final_data.shape[0]
)

# %%
final_data.to_excel(out_data_file, index=False)

# %%
print("""
In Principal Component Analysis (PCA), we reduce the number of features to a smaller number of features that explain the most variance in the data.
When deciding the number of components to consider, one of the methods is to set a threshold on the explained variance ratio.
Below we have plotted the cumulative explained variance ratio for different values of the explained variance threshold.
A threshold of 0.80 means that 80% of the variance in the data is explained by optimal n.

The Lancet study by Hampshire et al. (2020) performed PCA on the scores of all cognitive tests and picked the FIRST principal component.
They, however, did not specify the explained variance by the first principal component.
In our case, the FIRST principal component explains only about 45% of the data. Unsure on how to proceed.
""")

thresholds = [0.8, 0.9, 0.95, 0.99]
for measure_list in measure_lists:
    print('-'*100)
    print('Performing PCA for', measure_list, '\n', measure_lists[measure_list][1:])
    print('-'*100)
    doPCA(measure_lists[measure_list], thresholds, title='PCA_' + measure_list)

# %%
df = final_data.copy()
df.head()

# %%
if not save:
    # * Plotting the distribution of the composite score and comparing them across the different groups.

    from scipy import stats as sp

    groups = [
        ['none'], 
        ['mild'], 
        # ['mdrt'], 
        # ['sevr'], 
        # ['none', 'mild'], 
        ['mdrt', 'sevr']
    ]
    fig, ax = plt.subplots(figsize=(10, 6))
    for group in groups:
        print(group)
        sns.kdeplot(data=final_data[final_data['covid_grp'].isin(group)], x='CognitiveCompositeScore', ax=ax, label=group)
    ax.legend()
    for group in groups:
        print(group)
        try:
            print('\t', sp.shapiro(final_data[final_data['covid_grp'].isin(group)]['CognitiveCompositeScore'].dropna()))
        except:
            print('\tError')
    for idx1, grp1 in enumerate(groups):
        for idx2, grp2 in enumerate(groups):
            if grp1 != grp2 and idx1 < idx2:
                print(grp1, grp2)
                print('\t', sp.ttest_ind(final_data[final_data['covid_grp'].isin(grp1)]['CognitiveCompositeScore'].dropna(), final_data[final_data['covid_grp'].isin(grp2)]['CognitiveCompositeScore'].dropna()))

# %%
if not save:
    ms = ['ZEROBACK_dPrime', 'ONEBACK_dPrime', 'TWOBACK_dPrime', 'STROOP_IE_acc', 'MST_LDI', 'CognitiveCompositeScore']

    for m in ms:
        print('-' * 50)
        print(m)
        print('-' * 50)
        fig, ax = plt.subplots(figsize=(10, 6))
        for group in groups:
            print(group)
            sns.kdeplot(data=final_data[final_data['covid_grp'].isin(group)], x=m, ax=ax, label=group)
        ax.legend()

        for idx1, grp1 in enumerate(groups):
            for idx2, grp2 in enumerate(groups):
                if grp1 != grp2 and idx1 < idx2:
                    print(grp1, grp2)
                    print('\t', sp.ttest_ind(final_data[final_data['covid_grp'].isin(grp1)][m].dropna(), final_data[final_data['covid_grp'].isin(grp2)][m].dropna()))
        print('\n' * 2)

# %%
if not save:
    tmp_data = final_data.copy()
    tmp_data['covid_grp'] = tmp_data['covid_grp'].apply(lambda x: 'mdrtSevr' if x in ['mdrt', 'sevr'] else x)
    sns.boxplot(data=tmp_data[tmp_data['covid_grp']!='asym'], x='covid_grp', y='CognitiveCompositeScore')

# %% [markdown]
# # Resetting stdout

# %%
if save:
    sys.stdout = orig_stdout
    f.close()


