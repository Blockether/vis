# Run from the repository root in an x64 Visual Studio developer shell.
# Use GraalVM Community Edition 25 with native-image on PATH.
$ErrorActionPreference = 'Stop'
$null = New-Item -ItemType Directory -Force target/toy-worker
& javac.exe -d target/toy-worker test/resources/fixtures/runtime/ToyWorker.java
if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
& native-image.cmd '-J-Xmx3g' --parallelism=2 -cp target/toy-worker -o target/toy-worker/ToyWorker ToyWorker
if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
Write-Output 'Set VIS_TOY_WORKER_EXE to the full path of target/toy-worker/ToyWorker.exe.'
