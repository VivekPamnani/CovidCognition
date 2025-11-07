# %%
import pandas as pd
import numpy as np
import os
from IPython.display import display

# %%
# folder_path = input("Please enter the folder where all files are present")
folder_path = "data"
if not os.path.exists(folder_path + '/csv_files'):
    os.makedirs(folder_path + '/csv_files')

# %%
print(folder_path)

# %%
main_data_file = folder_path + '/data.csv'

main_data = pd.read_csv(main_data_file, error_bad_lines = True)
# print(main_data)

# %%
df = pd.DataFrame(main_data)
df = df.fillna(value=np.nan)
# cols = [8,9,10] # Stroop, Sart , N-Back Task Columns
cols = ['zeroback:1', 'oneback:1', 'twoback:1', 'stroop:1', 'sart:1']
df = df[cols]
relevant_file_headers = list(df.columns.values.tolist())

# %%
print(relevant_file_headers)

# %%
import os

headers = [
    # N-BACK 0
    [
        "BlockNumber",
        "Trial Number",
        "Type of Trial",
        "Score",
        "Match",
        "Miss",
        "False Alarm",
        "Reaction Time",
        "Memory",
        "Current Letter",
        "NBack1",
        "NBack2"
    ],
    # N-BACK 1
    [
        "BlockNumber",
        "Trial Number",
        "Type of Trial",
        "Score",
        "Match",
        "Miss",
        "False Alarm",
        "Reaction Time",
        "Memory",
        "Current Letter",
        "NBack1",
        "NBack2"
    ],
    # N-BACK 2
    [
        "BlockNumber",
        "Trial Number",
        "Type of Trial",
        "Score",
        "Match",
        "Miss",
        "False Alarm",
        "Reaction Time",
        "Memory",
        "Current Letter",
        "NBack1",
        "NBack2"
    ],
    # STROOP TASK HEADERS
    [
        "name of block",
        "name of the word",
        "the color the word is printed in",
        "Stroop color match (1=compatible, 0=incompatible)",
        "tablerow number",
        "the pressed key number",
        "Status (1=correct, 2=wrong, 3=timeout)",
        "Response time (milliseconds)"
    ], 
    # SART TASK        
    [
        "name of block",
        "number of the block",
        "go or no-go trial",
        "digit",
        "size of the stimulus",
        "response outcome",
        "reaction time",
    ]
]

for header, header_list in  zip(relevant_file_headers, headers ):
    # read the colm
    file_names = df.loc[:, header]
    for file_name in file_names:
        # read a text file and convert to csv using pandas
        if file_name is not np.nan:
            file_name_temp = "data/" + file_name
            
            print("Reading " , file_name_temp)
            fin = open(file_name_temp, "rt")
            fout = open("out.txt", "wt")

            for line in fin:
                fout.write(' '.join(line.split()))
                fout.write('\n')
            fin.close()
            fout.close()
            
            account = pd.read_csv("out.txt", delimiter=' ', error_bad_lines=True)
            
            account.to_csv("data/csv_files/"+file_name[:-4]+".csv" , index=None, header=header_list)
            
    
os.remove("out.txt")

# %%
# We want, for every participant, Stroop Score, Sart Score , N-Back Score
# print(main_data)
scoreDf = pd.DataFrame(main_data)
scoreDf = scoreDf.fillna(value=np.nan)

cols = ['participant', 'zeroback:1', 'oneback:1', 'twoback:1', 'stroop:1', 'sart:1']
# cols = [0,8,9,10] # Stroop, Sart , N-Back Task Columns
scoreDf = scoreDf[cols]

relevant_file_headers = list(scoreDf.columns.values.tolist())
# display(scoreDf)




# %%
def read_file(file_name):
    file_path = "data/csv_files/" + file_name[:-4] + ".csv"
    df = pd.read_csv(file_path)
    print(df.columns)
    return df

# %%
def calculate_stroop_score(stroop_file):
    if stroop_file is not np.nan:
        df = read_file(stroop_file)
    df.columns
    avg_responsetime = df['Response time (milliseconds)'].mean()
    freq = df.groupby('Status (1=correct, 2=wrong, 3=timeout)').count().reset_index()

    # print(avg_responsetime)
    # display(freq)
    accuracy = freq.iloc[0][1] / len(df)
    # print("old accu ", accuracy)
    try:
        idx = int(freq.index[freq['Status (1=correct, 2=wrong, 3=timeout)'] == 1][0])
    except:
        idx = np.nan
    # print("idx", idx)
    # display(freq.iloc[0][1])
    if idx is not np.nan:
        accuracy = freq.iloc[idx][1] / len(df)
    else:
        accuracy = 0
    # print("new accu ", accuracy)
    return [avg_responsetime, accuracy]

# %%
def calculate_sart_score(sart_file):
    if sart_file is not np.nan:
        df = read_file(sart_file)
#     df.columns
    avg_responsetime = df['reaction time'].mean()
    # display(df)
    # display(df[df['go or no-go trial'] == 1])
    avg_responsetime_go = df[df['go or no-go trial'] == 1]['reaction time'].mean()
    # display(df[df['go or no-go trial'] == 0])
    avg_responsetime_nogo = df[df['go or no-go trial'] == 0]['reaction time'].mean()
    freq = df.groupby('response outcome').count().reset_index()
#     display(freq)

#     print("Average response times: ", avg_responsetime, avg_responsetime_go, avg_responsetime_nogo)

    # net accuracy
    accuracy = freq.iloc[1][1] / len(df)

    # accuracy on go trials
#     print("FOR GOOO")
    df_go = df[df['go or no-go trial'] == 1]
    freq = df_go.groupby('response outcome').count().reset_index()
#     display(freq)
    # accuracy_go = freq.iloc[1][1] / len(df)
    try:
        idx = int(freq.index[freq['response outcome'] == 1][0])
    except:
        idx = np.nan
#     print("idx", idx)
    # display(freq.iloc[0][1])
    if df_go.empty or idx is np.nan:
        accuracy_go = 0
    else:
        accuracy_go = freq.iloc[idx][1] / len(df_go)
        # print(freq.iloc[idx][freq.columns[1]])

#     print("go acc ", accuracy_go)

    # accuracy on no-go trials
#     print("FOR NO GOOO")
    df_nogo = df[df['go or no-go trial'] == 0]
#     display(df_nogo)    
    freq = df_nogo.groupby('response outcome').count().reset_index()
#     display(freq)
    # accuracy_go = freq.iloc[1][1] / len(df)
    try:
        idx = int(freq.index[freq['response outcome'] == 1][0])
    except:
        idx = np.nan
#     print("idx", idx)
    # display(freq.iloc[0][1])
    if df_go.empty or idx is np.nan:
        accuracy_nogo = 0
    else:
        accuracy_nogo = freq.iloc[idx][1] / len(df_nogo)
        # print(freq.iloc[idx][freq.columns[1]])

#     print("nogo acc ", accuracy_nogo)
#     print(accuracy, accuracy_go, accuracy_nogo)

    return [avg_responsetime, avg_responsetime_go, avg_responsetime_nogo, accuracy, accuracy_go, accuracy_nogo]

# %%
def calculate_nback_score(nback_file):
    if nback_file is np.nan:
        return []
    df = read_file(nback_file)
    # display(df)
    avg_reaction_time = df['Reaction Time'].mean()
    score = df['Score'].sum()
    # divide the score by total number of trials to get accuracy
    
    match_rate = df['Match'].sum()
    # divide this by df['Type of Trial'].sum()
    
    miss_rate = df['Miss'].sum()
    # divide this by df['Type of Trial'].sum()
    
    false_alarms = df['False Alarm'].sum()
    # divide this by len(df['Type of Trial']) - df['Type Of Trial'].sum()
    # display(df[df['Current Letter'] == df['NBack2']])
    
    # return
    # display(df['Score' == 1])
    # print(len(df[df['Type of Trial'] == 1]))
    return [score, match_rate, miss_rate,false_alarms, avg_reaction_time]

# %%
scoreColumns = ['participant', 'stroop_score', 'sart_score', 'nback_score']
scores = pd.DataFrame(scoreColumns)
scoreDf = scoreDf.dropna()
scoreDf

# %%
indexDict = {}
scores
for idx, row in scoreDf.iterrows():
    participant_ID = idx
    # print(row)

# %%
def flatten(S):
    if S == []:
        return S
    if isinstance(S[0], list):
        return flatten(S[0]) + flatten(S[1:])
    return S[:1] + flatten(S[1:])

# %%
# scoreDf is the dataFrame of concern
scoreColumns = ['STROOP_avg_responsetime',
                'STROOP_accuracy',
                'SART_avg_responsetime', 
                'SART_avg_responsetime_go', 
                'SART_avg_responsetime_nogo', 
                'SART_accuracy', 
                'SART_accuracy_go',
                'SART_accuracy_nogo',
                'ZEROBACK_score', 
                'ZEROBACK_match_rate',
                'ZEROBACK_miss_rate',
                'ZEROBACK_false_alarms', 
                'ZEROBACK_avg_reaction_time',
                'ONEBACK_score', 
                'ONEBACK_match_rate',
                'ONEBACK_miss_rate',
                'ONEBACK_false_alarms', 
                'ONEBACK_avg_reaction_time',
                'TWOBACK_score', 
                'TWOBACK_match_rate',
                'TWOBACK_miss_rate',
                'TWOBACK_false_alarms', 
                'TWOBACK_avg_reaction_time'
               ]
scores = pd.DataFrame([], columns=scoreColumns)
# print(scores)

indexDict = {}

for idx, row in scoreDf.iterrows():
    participant_ID = idx
    participant_name = row['participant']
    indexDict[participant_name] = participant_ID

    stroop_file_name, sart_file_name, zeroback_file_name, oneback_file_name, twoback_file_name = row['stroop:1'], row['sart:1'], row['zeroback:1'], row['oneback:1'], row['twoback:1']
    # print(row)
    print("Parsing files for participant ID ", participant_ID, "...")
    
    stroop_score = calculate_stroop_score(stroop_file_name)
    sart_score = calculate_sart_score(sart_file_name)
    zeroback_score = calculate_nback_score(zeroback_file_name)
    oneback_score = calculate_nback_score(oneback_file_name)
    twoback_score = calculate_nback_score(twoback_file_name)
    
    scoreRow = [stroop_score, sart_score, zeroback_score, oneback_score, twoback_score]
    scoreRow = flatten(scoreRow)
    # print("len", len(scoreRow), len(scores.columns))
    scores.loc[len(scores.index)] = scoreRow

# display(scores)

# %%
# display(scores['sart_score'])

# %%
main_df = pd.DataFrame(main_data)
main_df = main_df.fillna(value=np.nan)

# edit this array for the new data
relevant_cols = ['stroop:1', 'sart:1', 'zeroback:1', 'oneback:1', 'twoback:1']

main_df = main_df.dropna(subset=relevant_cols)
# display(main_df)

# %%
final_df = main_df.copy()
final_df[scores.columns] = scores[scores.columns].values
print(final_df.columns)
# display(final_df)

# %%
final_df.to_csv(folder_path + '/final.csv')




