# Set the path to the Python file to read
$expParser = ".\parse1_expData.py"
$surveyParser = ".\parse2_surveyData.py"
$expOut = ".\expParser.py"
$surveyOut = ".\surveyParser.py"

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

if (Test-Path $expParser) {
  # Delete the file
  Remove-Item $expParser
}

if (Test-Path $surveyParser) {
  # Delete the file
  Remove-Item $surveyParser
}