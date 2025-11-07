import pandas as pd

parts = []
for i in range(1, 7):
    p = len(pd.read_excel('data_' + str(i) + '/data.xlsx'))
    parts.append(p)
print("Participants in each session:", parts)
print("Attrition rates (in %):", [round(_/parts[0]*100) for _ in parts])