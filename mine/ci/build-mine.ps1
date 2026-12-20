$ErrorActionPreference = "Stop"

$ScriptDir = Split-Path -Parent $MyInvocation.MyCommand.Path
$ProjectRoot = (Resolve-Path (Join-Path $ScriptDir "..")).Path

$miserBin = if ($env:MISER_BIN) { $env:MISER_BIN } else { "miser" }

Push-Location $ProjectRoot
try {
  & $miserBin ci/build-mine.lisp

  if ($LASTEXITCODE -ne 0) {
    exit $LASTEXITCODE
  }
} finally {
  Pop-Location
}
