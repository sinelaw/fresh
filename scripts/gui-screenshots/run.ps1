# Run the GUI build on Windows and screenshot the scenes gui_check.ts sets up:
# a Rust file in the quiet theme (font), Nerd Font icons, pictures read from
# PNG files, a program's kitty graphics in a terminal pane, a menu over
# them, and right-to-left text (Hebrew, Arabic, mixed) with the UI left to
# right and mirrored. Used by .github/workflows/gui-windows-screenshots.yml.
#
#   run.ps1 -Fresh target\debug\fresh.exe -Out screenshots
#
# The screenshots, the editor's log and any error go to -Out.

param(
    [Parameter(Mandatory)] [string] $Fresh,
    [Parameter(Mandatory)] [string] $Out,
    [int] $StageTimeoutSec = 180
)

$ErrorActionPreference = 'Stop'
$here = $PSScriptRoot
$repo = Resolve-Path (Join-Path $here '..\..')
$Fresh = (Resolve-Path $Fresh).Path
New-Item -ItemType Directory -Force $Out | Out-Null
$Out = (Resolve-Path $Out).Path

# The scene files, in a folder of their own (the editor's working directory).
$work = Join-Path $env:RUNNER_TEMP 'gui-check'
if (-not $env:RUNNER_TEMP) { $work = Join-Path $env:TEMP 'gui-check' }
Remove-Item -Recurse -Force $work -ErrorAction SilentlyContinue
New-Item -ItemType Directory -Force $work | Out-Null
Copy-Item (Join-Path $here 'kitty_demo.py'), (Join-Path $here 'icons.txt'), (Join-Path $here 'rtl.txt') $work
Copy-Item (Join-Path $repo 'crates\fresh-editor\src\main.rs') $work
$python = (Get-Command python).Source
& $python (Join-Path $here 'make_images.py') $work
if ($LASTEXITCODE -ne 0) { throw "make_images.py failed" }

# The editor's config folder on Windows is %APPDATA%\fresh: the quiet theme,
# and gui_check.ts as a user plugin. The editor finds that folder through the
# shell, not the environment, so it is used in place; whatever was there is
# put back at the end (run locally, it is a developer's own config).
$config = Join-Path $env:APPDATA 'fresh'
$configFile = Join-Path $config 'config.json'
$plugin = Join-Path $config 'plugins\gui_check.ts'
# Kept beside it, out of $work (emptied each run): a run stopped before it
# put the config back leaves it there, and the next run puts it back first.
$saved = Join-Path $config 'config.json.gui-check-saved'
if (Test-Path $saved) { Move-Item $saved $configFile -Force }
$hadConfig = Test-Path $configFile
if ($hadConfig) { Copy-Item $configFile $saved }
New-Item -ItemType Directory -Force (Join-Path $config 'plugins') | Out-Null
Set-Content -Path $configFile -Value '{"theme":"quiet"}' -Encoding utf8
Copy-Item (Join-Path $here 'gui_check.ts') $plugin
function Restore-Config {
    Remove-Item $plugin -Force -ErrorAction SilentlyContinue
    if ($hadConfig) { Move-Item $saved $configFile -Force }
    else { Remove-Item $configFile -Force -ErrorAction SilentlyContinue }
}

Add-Type -AssemblyName System.Windows.Forms, System.Drawing
function Save-Screen([string] $path) {
    $b = [System.Windows.Forms.Screen]::PrimaryScreen.Bounds
    $bmp = New-Object System.Drawing.Bitmap $b.Width, $b.Height
    $g = [System.Drawing.Graphics]::FromImage($bmp)
    $g.CopyFromScreen($b.Location, [System.Drawing.Point]::Empty, $b.Size)
    $bmp.Save($path, [System.Drawing.Imaging.ImageFormat]::Png)
    $g.Dispose(); $bmp.Dispose()
}

$env:FRESH_GUI_CHECK_DIR = $work
$env:FRESH_GUI_CHECK_PYTHON = $python
$log = Join-Path $Out 'fresh.log'
$proc = $null
$failed = $null
try {
    $proc = Start-Process -FilePath $Fresh -WorkingDirectory $work -PassThru `
        -ArgumentList '--gui', '--no-session', '--log-file', "`"$log`""
    foreach ($n in 1..7) {
        $ready = Join-Path $work "$n.ready"
        $deadline = (Get-Date).AddSeconds($StageTimeoutSec)
        while (-not (Test-Path $ready)) {
            if (Test-Path (Join-Path $work 'error')) { throw "gui_check: $(Get-Content (Join-Path $work 'error'))" }
            if ($proc.HasExited) { throw "the editor exited with code $($proc.ExitCode) before scene $n" }
            if ((Get-Date) -gt $deadline) { throw "scene $n was not ready within $StageTimeoutSec s" }
            Start-Sleep -Milliseconds 200
        }
        $name = (Get-Content $ready -Raw).Trim()
        $shot = Join-Path $Out ("{0}-{1}.png" -f $n, $name)
        Save-Screen $shot
        Write-Host "screenshot $shot"
        Set-Content -Path (Join-Path $work "$n.done") -Value ''
    }
} catch {
    $failed = $_
    Save-Screen (Join-Path $Out 'failure.png')
} finally {
    # The editor and what it started (the terminal pane's python), and
    # nothing else on the machine.
    if ($proc -and -not $proc.HasExited) { & taskkill.exe /T /F /PID $proc.Id | Out-Null }
    Restore-Config
}

# Which GPU adapter wgpu picked (a runner has no GPU: WARP, or none).
if (Test-Path $log) {
    Select-String -Path $log -Pattern 'adapter|AdapterInfo|Renderer:' | Select-Object -First 15 |
        ForEach-Object { Write-Host $_.Line }
}
if ($failed) { throw $failed }
