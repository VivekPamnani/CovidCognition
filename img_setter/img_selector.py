import pandas as pd
import sys
from IPython.display import display
try: 
    set_size = int(sys.argv[1])
    set_num = int(sys.argv[2])
except:
    print("no set size entered")
    sys.exit(1)

def select():
    df = pd.read_csv("Set" + str(set_num) + " bins.txt", delimiter='\t', names=['img', 'bin'])

    df_1 = df[df['bin'] == 1].sample(n = int(set_size/5*3))
    df_2 = df[df['bin'] == 2].sample(n = int(set_size/5*3))
    df_3 = df[df['bin'] == 3].sample(n = int(set_size/5*3))
    df_4 = df[df['bin'] == 4].sample(n = int(set_size/5*3))
    df_5 = df[df['bin'] == 5].sample(n = int(set_size/5*3))

    df_list = pd.concat([df_1, df_2, df_3, df_4, df_5]).sort_values('img')
    df_out = pd.DataFrame(columns=['A', 'B', 'bin'])
    df_out['A'] = df_list['img'].apply(lambda x: "p"+str("%03d" % x)+"a")
    df_out['B'] = df_list['img'].apply(lambda x: "p"+str("%03d" % x)+"b")
    df_out['bin'] = df_list['bin']

    df_out.to_csv("set_" + str(set_num) + "_1_bins.txt", sep='\t', header=False, index=False)
    df_out['A'] = df_out['A'].apply(lambda x: "  "+x)
    df_out['B'] = df_out['B'].apply(lambda x: "  "+x)
    df_out.to_csv("img_list_" + str(set_num) + ".txt", sep='\n', header=False, index=False, columns=['A', 'B'])
    

if __name__ == "__main__":
    # for set_num in range(1,7):
    #     select()
    select()