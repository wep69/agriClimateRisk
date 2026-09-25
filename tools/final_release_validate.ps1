param([string]$Root = (Get-Location).Path)
$ErrorActionPreference = "Stop"
& Rscript (Join-Path $Root "tools/final_release_validate.R") $Root
if ($LASTEXITCODE -ne 0) { exit $LASTEXITCODE }
