# Takes one winget package through its life on this machine, from a directory of
# manifests: validate, install, run, uninstall.
#
#   python scripts/winget-publish.py --gui --render manifests 0.1.99
#   scripts/winget-test.ps1 -Manifests manifests -Command fresh-gui -Version 0.1.99
#
# Run by .github/workflows/winget-test.yml. Needs an elevated shell: winget
# installs from local manifests only once an administrator has allowed it. It
# really installs and removes the package, so mind a copy you already have.
param(
  [Parameter(Mandatory)] [string] $Manifests,
  # The command the package puts on PATH.
  [Parameter(Mandatory)] [string] $Command,
  [Parameter(Mandatory)] [string] $Version,
  [string] $LogDir = 'winget-logs'
)
$ErrorActionPreference = 'Stop'
$Manifests = (Resolve-Path $Manifests).Path

# Installing from local manifests, winget marks the download as coming from the
# internet, and SmartScreen then holds an unsigned installer behind a dialog
# nobody here can answer. A package from winget's own catalog is marked trusted
# and never meets it, so skipping the check is what users get.
$env:SEE_MASK_NOZONECHECKS = '1'

$AllowedExit = @(0)
# APPINSTALLER_CLI_ERROR_MANIFEST_VALIDATION_WARNING
$ValidationWarning = -1978335192

function Invoke-Winget {
  Write-Host "::group::winget $args"
  # Without the progress spinner, which is a line per frame in a log.
  & winget @args | Tee-Object -Variable output |
    Where-Object { $_ -notmatch '^\s*[-\\|/]?\s*$' } | Out-Host
  $script:LastOutput = $output
  $code = $LASTEXITCODE
  Write-Host '::endgroup::'
  if ($code -notin $AllowedExit) { throw ('winget {0} exited with 0x{1:X8}' -f $args[0], $code) }
}

# A new terminal's PATH: the installers change the registry, not this process.
function Find-Command {
  $env:Path = [Environment]::GetEnvironmentVariable('Path', 'Machine') + ';' +
    [Environment]::GetEnvironmentVariable('Path', 'User')
  Get-Command $Command -CommandType Application -ErrorAction SilentlyContinue | Select-Object -First 1
}

Invoke-Winget --version

try {
  # `winget validate` only warns about a missing or mismatched schema header,
  # which winget-pkgs rejects (microsoft/winget-pkgs#513552), so a warning fails
  # here like an error. The exception is one the terminal editor's manifest has
  # always had and winget-pkgs accepts.
  $AllowedExit = 0, $ValidationWarning
  Invoke-Winget validate --manifest $Manifests --disable-interactivity
  $AllowedExit = @(0)
  $warnings = @($LastOutput | Where-Object { $_ -match '^Manifest (Warning|Error):' } |
    Where-Object { $_ -notmatch 'Scope is not supported for InstallerType portable' })
  if ($warnings) { throw "winget validate: $($warnings -join '; ')" }

  if ($found = Find-Command) { throw "$Command is already installed: $($found.Source)" }
  Invoke-Winget settings --enable LocalManifestFiles
  Invoke-Winget install --manifest $Manifests --silent --disable-interactivity `
    --accept-package-agreements --accept-source-agreements

  $found = Find-Command
  if (-not $found) { throw "$Command is not on PATH after the install" }
  # Through files: fresh-gui is a windowed program, which PowerShell neither
  # waits for nor reads from when it is called directly.
  $out = New-TemporaryFile
  $p = Start-Process $found.Source '--version' -Wait -PassThru -NoNewWindow -RedirectStandardOutput $out
  $printed = "$(Get-Content $out -Raw)".Trim()
  Write-Host "$($found.Source) --version: $printed"
  if ($p.ExitCode -ne 0) { throw "$Command --version exited with $($p.ExitCode)" }
  if ($printed -notmatch "(^|\s)$([regex]::Escape($Version))(\s|$)") {
    throw "$Command --version does not report $Version"
  }

  # winget finds the installed copy by the manifest's ProductCode, so this also
  # says whether an upgrade would recognise it.
  Invoke-Winget uninstall --manifest $Manifests --silent --disable-interactivity `
    --accept-source-agreements
  # Inno Setup's uninstaller finishes in a copy of itself, after it returns.
  for ($i = 0; $i -lt 60 -and (Find-Command); $i++) { Start-Sleep 1 }
  if ($found = Find-Command) { throw "uninstalling left $($found.Source) on PATH" }
  Write-Host "$Command ${Version}: validated, installed, ran and uninstalled"
} finally {
  $logs = Join-Path $env:LOCALAPPDATA 'Packages\Microsoft.DesktopAppInstaller_8wekyb3d8bbwe\LocalState\DiagOutputDir'
  if (Test-Path $logs) { Copy-Item $logs $LogDir -Recurse -Force }
}
