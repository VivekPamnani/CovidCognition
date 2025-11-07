# Set the path to the Python executable
$python = "C:\Program Files\Python310\python.exe"


# Set the path to the Python file to read
$pieMaker = ".\genCharts.py"
$pieOut = ".\pieGen.py"

if (Test-Path $pieOut) {
  for ($i = 1; $i -le 1; $i++) {
    & $python $pieOut "-n $i"
  }
  exit
}

(Get-Content $pieMaker) | 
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
    } | Set-Content $pieOut

if (Test-Path $pieMaker) {
  # Delete the file
  Remove-Item $pieMaker
}

# Run the Python script and pass the arguments to it
for ($i = 1; $i -le 1; $i++) {
  & $python $pieOut "-n $i"
}