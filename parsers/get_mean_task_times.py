import glob
import re

import matplotlib.pyplot as plt
import pandas as pd
import seaborn as sns


def find_nback_value(filepath, exp):
    # Open the file in read-only mode
    with open(filepath, 'r') as f:
        # Read all lines in the file
        lines = f.readlines()
        
    # Iterate through each line
    for i, line in enumerate(lines):
        # Check if the line matches "l: exp"
        if re.match(f'l: {exp}', line):
            # Assume the next line is of the format "T: <int>"
            # Get the value of <int>
            nback_value = int(lines[i+2].split(': ')[1])
            # Return the value
            return nback_value
            
    # If the line is not found, return None
    return None

for sessnum in range(1, 7):
# sessnum = 1
    newlist = glob.glob('D:\work\CogSciResearch\data_' + str(sessnum) + '\survey_data\*txt') # * means all if need specific format then *.csv
    times_df = pd.DataFrame(columns=['nback', 'stroop', 'mst'])
    tasks = ['nback', 'stroop', 'mst']
    for it in newlist:
        times_df.loc[len(times_df.index)] = [find_nback_value(it, exp) for exp in tasks]
    # print(data=times_df['mst'])

    # print(times_df['mst'].dropna())
    # fig, ax = plt.subplots(figsize=(4,4))
    # sns.kdeplot(data=times_df['mst'].dropna(), ax=ax)
    # plt.show()
    mean_times = {
        'nback': times_df['nback'].median()/60000,
        'stroop': times_df['stroop'].median()/60000,
        'mst': times_df['mst'].median()/60000,
    }

    print("Session " + str(sessnum), mean_times)
