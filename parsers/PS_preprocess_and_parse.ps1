# Set the path to the Python file to read
$expParser = ".\parse1_expData.py"
$surveyParser = ".\parse2_surveyData.py"
$pcaParser = ".\parse3_PCA.py"
$expOut = ".\expParser.py"
$surveyOut = ".\surveyParser.py"
$pcaOut = ".\pcaParser.py"

(Get-Content $expParser) | 
    Foreach-Object {
        $_ # send the current line to output
        if ($_ -match "sessnum = ") 
        {
            #Add Lines after the selected pattern 
            "import argparse, sys"
            "parser=argparse.ArgumentParser()"
            "parser.add_argument('-n', '--num', action='store', help='Choose whether to save the output or print inline.')"
            "args=parser.parse_args()"
            "sessnum = int(args.num)"
        }
    } | Set-Content $expOut

(Get-Content $surveyParser) | 
    Foreach-Object {
        $_ # send the current line to output
        if ($_ -match "sessnum = ") 
        {
            #Add Lines after the selected pattern 
            "import argparse, sys"
            "parser=argparse.ArgumentParser()"
            "parser.add_argument('-n', '--num', action='store', help='Choose whether to save the output or print inline.')"
            "args=parser.parse_args()"
            "sessnum = int(args.num)"
        }
    } | Set-Content $surveyOut

(Get-Content $pcaParser) | 
    Foreach-Object {
        $_ # send the current line to output
        if ($_ -match "sessnum = ") 
        {
            #Add Lines after the selected pattern 
            "import argparse, sys"
            "parser=argparse.ArgumentParser()"
            "parser.add_argument('-n', '--num', action='store', help='Choose whether to save the output or print inline.')"
            "args=parser.parse_args()"
            "sessnum = int(args.num)"
            "save = True" # ! Should be set to True when running the script
        }
    } | Set-Content $pcaOut


$python = "C:\Program Files\Python310\python.exe"

for ($i = 1; $i -le 6; $i++) {
  & $python $expOut "-n $i"
  & $python $surveyOut "-n $i"
  & $python $pcaOut "-n $i"
}

if (Test-Path $expParser) {
  # Delete the file
  Remove-Item $expParser
}

if (Test-Path $surveyParser) {
  # Delete the file
  Remove-Item $surveyParser
}

if (Test-Path $pcaParser) {
  # Delete the file
  Remove-Item $pcaParser
}