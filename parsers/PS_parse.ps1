# Set the path to the Python executable
$python = "C:\Program Files\Python310\python.exe"

# Set the path to the Python script to run
$expParser = ".\expParser.py"
$surveyParser = ".\surveyParser.py"

# Set the arguments to pass to the Python script
# $arguments = "-n "

# Run the Python script and pass the arguments to it
for ($i = 1; $i -le 6; $i++) {
  & $python $expParser "-n $i"
  & $python $surveyParser "-n $i"
}
