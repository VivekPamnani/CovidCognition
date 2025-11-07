# CogSciResearch

## To do: 
* ~~check stimulus display times (maybe key press has some effect)~~
* ~~for parsing MST, convert $t to file name (e.g., 23 to p011b)~~
* NOTE: pold values might be useless on an individual level. it might be more useful to calculate pold values, for say, a given age range
* ~~Check sart/nback/stroop RT~~
* ~~Fix month of getting infected~~
* Elaborate a bit on covid severity question
* ~~average RT (exclude no response; like 2000,3000, etc.)~~ RESOLVED (nothing was wrong)
  * ~~stroop response time too high~~ 
  * ~~sart response time too low~~ 
* seems fine but verify the logic of calc_<n>back_score

## Study information:
https://rog-v.notion.site/Vivek-Pamnani-5th-Year-CogSci-Research-1e89a08cebd8463692b7f324d1f50618

<br>

---

<br>

## Pipeline

### MST

1. Place the "Set\<num> bins.txt" in ./img_setter/
2. Run `img_selector.py` script in the directory.
3. This will generate two files: 'set_\<num>_1_bins.txt' and 'img_list_\<num>.txt'.
   1. **`set_\<num>_1_bins.txt`** is a file listing image pairs with similarity level.
   2. **`img_list_\<num>.txt`** is a file listing all image files (to be pasted in Psytoolkit experiment script).
4. NOTE that you would have to rename the files in the directory 'Set \<num>' containing all the images. 001a.png &rarr; p001a.png
5. Powershell command for the above is:
```
(Get-ChildItem -File) | Rename-Item -NewName {$_.Name -replace "^","p"}
```

### Data parsing

1. Run `db_auto_backup.pyw` in the root. This will fetch the latest 'codes' table from the the website.
2. `cd parsers/`
3. Export `parse1_expData.ipynb` to `parse1_expData.py`
4. Export `parse2_surveyData.ipynb` to `parse2_surveyData.py`
5. Export `parse3_PCA.ipynb` to `parse3_PCA.py`
6. Run `preprocess_and_parse.ps1`. This will create  and run two files in the current directory:
   1. `expParser.py`
   2. `surveyParser.py`
7. For each session number (range: [1, 6]), the final table is stored in `./data_<int>/final_<int>.xlsx` file.
8. Run `genCharts.py` to get demographic pie charts (data only considered from first session).

Note: Change exp_final format to xlsx? Diff b/w csv vs xlsx (in Pandas) in a db with NaN values (csv seems to leave them empty, potential incorrect reads).

### Data Analysis [for session 1]

1. Run `analysis.ipynb` for each session number. If you'd like to save the charts, set the variable `save = 1`.
2. Run `analysis_glm_new_mdrtplus.ipynb`
3. Run `gen_glm_report.ipynb`. 
4. GLM reports will be saved in `./parsers/glm_models/mdrtplus/1/report.txt`