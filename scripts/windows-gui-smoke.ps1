<#
.SYNOPSIS
  Smoke-test the Fresh GUI's integrated title bar on a real Windows desktop.

.DESCRIPTION
  Launches `fresh --gui`, then drives the window the way the shell does: it
  sends WM_NCHITTEST across the menu row and checks the answers (HTTOP at the
  top edge, HTCAPTION over the logo and the empty menu-row background,
  HTMINBUTTON / HTMAXBUTTON / HTCLOSE over the caption buttons, HTCLIENT over
  the "File" label), clicks maximize and close through the non-client
  messages the system would send, and takes screenshots. A second launch
  with the menu bar hidden checks the tab row takes over as the title bar,
  and a third with FRESH_GUI_SYSTEM_TITLE_BAR=1 checks the opt-out keeps the
  system caption.

  HTMAXBUTTON over the maximize button is what makes Windows 11 show the Snap
  Layouts flyout, so asserting it here is asserting Snap Layouts support.

  Used by .github/workflows/windows-gui-smoke.yml; runs locally too:
    pwsh scripts/windows-gui-smoke.ps1 -Exe target\debug\fresh.exe
#>
param(
    [Parameter(Mandatory = $true)][string]$Exe,
    [string]$OutDir = "gui-smoke",
    [string]$OpenFile = "README.md"
)

$ErrorActionPreference = 'Stop'
New-Item -ItemType Directory -Force -Path $OutDir | Out-Null
$OutDir = (Resolve-Path $OutDir).Path
$Exe = (Resolve-Path $Exe).Path

Add-Type -TypeDefinition @"
using System;
using System.Runtime.InteropServices;

public static class W {
    [StructLayout(LayoutKind.Sequential)] public struct RECT { public int Left, Top, Right, Bottom; }
    [StructLayout(LayoutKind.Sequential)] public struct POINT { public int X, Y; }

    [DllImport("user32.dll")] public static extern bool SetProcessDpiAwarenessContext(IntPtr v);
    [DllImport("user32.dll")] public static extern bool GetWindowRect(IntPtr h, out RECT r);
    [DllImport("user32.dll")] public static extern bool GetClientRect(IntPtr h, out RECT r);
    [DllImport("user32.dll")] public static extern bool ClientToScreen(IntPtr h, ref POINT p);
    [DllImport("user32.dll")] public static extern IntPtr SendMessageW(IntPtr h, uint m, IntPtr w, IntPtr l);
    [DllImport("user32.dll")] public static extern bool IsZoomed(IntPtr h);
    [DllImport("user32.dll")] public static extern bool SetForegroundWindow(IntPtr h);

    public const uint WM_NCHITTEST = 0x0084;
    public const uint WM_NCMOUSEMOVE = 0x00A0;
    public const uint WM_NCLBUTTONDOWN = 0x00A1;
    public const uint WM_NCLBUTTONUP = 0x00A2;

    public static void PerMonitorAware() {
        // DPI_AWARENESS_CONTEXT_PER_MONITOR_AWARE_V2 = -4: our coordinates
        // are then the same physical pixels the window procedure sees.
        SetProcessDpiAwarenessContext(new IntPtr(-4));
    }

    public static IntPtr Pack(int x, int y) {
        return new IntPtr(((y & 0xFFFF) << 16) | (x & 0xFFFF));
    }

    public static POINT ToScreen(IntPtr h, int cx, int cy) {
        var p = new POINT { X = cx, Y = cy };
        ClientToScreen(h, ref p);
        return p;
    }

    public static int Hit(IntPtr h, int cx, int cy) {
        var p = ToScreen(h, cx, cy);
        return (int)SendMessageW(h, WM_NCHITTEST, IntPtr.Zero, Pack(p.X, p.Y)).ToInt64();
    }

    // A click on a non-client part, as the system delivers it: the hit-test
    // code in wParam and the screen point in lParam.
    public static void NcClick(IntPtr h, int cx, int cy, int code) {
        var p = ToScreen(h, cx, cy);
        SendMessageW(h, WM_NCLBUTTONDOWN, new IntPtr(code), Pack(p.X, p.Y));
        SendMessageW(h, WM_NCLBUTTONUP, new IntPtr(code), Pack(p.X, p.Y));
    }

    public static void NcHover(IntPtr h, int cx, int cy, int code) {
        var p = ToScreen(h, cx, cy);
        SendMessageW(h, WM_NCMOUSEMOVE, new IntPtr(code), Pack(p.X, p.Y));
    }

}
"@

[W]::PerMonitorAware()

# Screenshots in script rather than in the compiled type: System.Drawing's
# compile-time references differ between Windows PowerShell and PowerShell 7
# (System.Drawing.Common pulls in private GDI+ assemblies), while loading it
# at run time works on both. A failed screenshot only warns.
Add-Type -AssemblyName System.Drawing
function Shot([IntPtr]$h, [string]$path) {
    try {
        $r = New-Object W+RECT
        [W]::GetWindowRect($h, [ref]$r) | Out-Null
        $w = $r.Right - $r.Left; $ht = $r.Bottom - $r.Top
        if ($w -le 0 -or $ht -le 0) { return }
        $b = New-Object System.Drawing.Bitmap $w, $ht
        $g = [System.Drawing.Graphics]::FromImage($b)
        $g.CopyFromScreen($r.Left, $r.Top, 0, 0, $b.Size)
        $b.Save($path, [System.Drawing.Imaging.ImageFormat]::Png)
        $g.Dispose(); $b.Dispose()
    }
    catch { Write-Warning "screenshot $path failed: $_" }
}

# Count clearly green pixels (the logo's leaf) in a client-area rectangle:
# proof that the post-processing pass drew the logo, which hit-testing alone
# cannot show.
function Green-Pixels([IntPtr]$h, [int]$w, [int]$ht) {
    try {
        $o = [W]::ToScreen($h, 0, 0)
        $b = New-Object System.Drawing.Bitmap $w, $ht
        $g = [System.Drawing.Graphics]::FromImage($b)
        $g.CopyFromScreen($o.X, $o.Y, 0, 0, $b.Size)
        $n = 0
        for ($y = 0; $y -lt $ht; $y++) {
            for ($x = 0; $x -lt $w; $x++) {
                $c = $b.GetPixel($x, $y)
                if ($c.G -gt $c.R + 40 -and $c.G -gt $c.B + 40) { $n++ }
            }
        }
        $g.Dispose(); $b.Dispose()
        return $n
    }
    catch { Write-Warning "pixel read failed: $_"; return -1 }
}

$HT = @{ 1 = 'CLIENT'; 2 = 'CAPTION'; 8 = 'MINBUTTON'; 9 = 'MAXBUTTON'; 12 = 'TOP'; 13 = 'TOPLEFT'; 14 = 'TOPRIGHT'; 20 = 'CLOSE' }
function Name([int]$code) { if ($HT.ContainsKey($code)) { $HT[$code] } else { "$code" } }

$failures = New-Object System.Collections.Generic.List[string]
function Check([bool]$ok, [string]$what) {
    if ($ok) { Write-Host "  PASS  $what" }
    else { Write-Host "  FAIL  $what"; $failures.Add($what) }
}

function Start-Fresh([string]$tag, [string[]]$extra = @()) {
    $log = Join-Path $OutDir "fresh-$tag.log"
    $argv = @('--gui', '--no-session', '--log-file', "`"$log`"") + $extra + @("`"$OpenFile`"")
    $p = Start-Process -FilePath $Exe -PassThru -ArgumentList $argv
    $deadline = (Get-Date).AddSeconds(90)
    while ((Get-Date) -lt $deadline) {
        Start-Sleep -Milliseconds 500
        if ($p.HasExited) { throw "fresh exited early (code $($p.ExitCode)); see $log" }
        $p.Refresh()
        if ($p.MainWindowHandle -ne [IntPtr]::Zero) { break }
    }
    if ($p.MainWindowHandle -eq [IntPtr]::Zero) { throw "no window after 90s; see $log" }
    # Let the first frames render and the frame switch settle.
    Start-Sleep -Seconds 6
    [W]::SetForegroundWindow($p.MainWindowHandle) | Out-Null
    Start-Sleep -Milliseconds 500
    return $p
}

function Client-Size([IntPtr]$h) {
    $r = New-Object W+RECT
    [W]::GetClientRect($h, [ref]$r) | Out-Null
    return @($r.Right, $r.Bottom)
}

# Distinct hit codes along row y, as runs, from x0 stepping by dx while
# x stays in [lo, hi).
function Runs([IntPtr]$h, [int]$y, [int]$x0, [int]$dx, [int]$lo, [int]$hi) {
    $runs = @()
    for ($xx = $x0; $xx -ge $lo -and $xx -lt $hi; $xx += $dx) {
        $c = [W]::Hit($h, $xx, $y)
        if ($runs.Count -eq 0 -or $runs[-1] -ne $c) { $runs += $c }
    }
    return , $runs
}
function Show-Runs($runs) { ($runs | ForEach-Object { Name $_ }) -join ' -> ' }

# --------------------------------------------------------------------------
Write-Host "== Integrated title bar =="
$p = Start-Fresh 'integrated'
$h = $p.MainWindowHandle

$wr = New-Object W+RECT
[W]::GetWindowRect($h, [ref]$wr) | Out-Null
$origin = [W]::ToScreen($h, 0, 0)
$cw, $ch = Client-Size $h
Write-Host "  window rect: ($($wr.Left),$($wr.Top))-($($wr.Right),$($wr.Bottom)); client origin: ($($origin.X),$($origin.Y)); client size: ${cw}x${ch}"
Check ($origin.Y -eq $wr.Top) "the client area starts at the window's top edge (system caption removed)"

# Scan down the empty part of the menu row.
$x = [int]($cw * 0.6)
$column = @()
for ($y = 0; $y -lt 60; $y++) { $column += [W]::Hit($h, $x, $y) }
Write-Host ("  hit codes down x=${x}: " + (($column | ForEach-Object { Name $_ }) -join ' '))
Check ($column[0] -eq 12) "top edge resizes (HTTOP at y=0)"
$yc = [Array]::IndexOf($column, 2)
Check ($yc -ge 0) "the menu row's empty background drags the window (HTCAPTION)"
if ($yc -lt 0) { $yc = 12 }
Check ($column[59] -eq 1) "below the menu row is ordinary client area"

# Scan the caption row from the right edge leftwards.
$row = @()
for ($xx = $cw - 1; $xx -ge [int]($cw * 0.5); $xx--) { $row += [W]::Hit($h, $xx, $yc) }
$runs = @()
foreach ($c in $row) { if ($runs.Count -eq 0 -or $runs[-1] -ne $c) { $runs += $c } }
Write-Host ("  hit codes right-to-left at y=${yc}: " + (($runs | ForEach-Object { Name $_ }) -join ' -> '))
Check (($runs -join ',').StartsWith('20,9,8,2')) "caption buttons read close, maximize, minimize, then caption, from the right"
$left = Runs $h $yc 0 1 0 ([int]($cw * 0.3))
Write-Host ("  hit codes left-to-right at y=${yc}: " + (Show-Runs $left))
Check (($left -join ',').StartsWith('2,1')) "the logo drags the window, then the 'File' label is clickable client area"
$green = Green-Pixels $h 48 30
Write-Host "  green pixels in the top-left corner: $green"
Check ($green -gt 20) "the logo is drawn at the top-left"

# Where each button is, for the clicks below.
$closeX = $cw - 2
$maxX = $cw - 1 - [Array]::IndexOf($row, 9)
$minX = $cw - 1 - [Array]::IndexOf($row, 8)
Write-Host "  minimize at x=$minX, maximize at x=$maxX, close at x=$closeX"

Shot $h (Join-Path $OutDir 'integrated.png')

# Hover the close button (informational: the real cursor is elsewhere, so the
# system may report a leave straight away).
[W]::NcHover($h, $closeX, $yc, 20)
Start-Sleep -Milliseconds 150
Shot $h (Join-Path $OutDir 'integrated-hover-close.png')

# Maximize through the caption button, as a click would.
[W]::NcClick($h, $maxX, $yc, 9)
Start-Sleep -Seconds 2
Check ([W]::IsZoomed($h)) "clicking the maximize button maximizes"
$origin = [W]::ToScreen($h, 0, 0)
Write-Host "  maximized client origin: ($($origin.X),$($origin.Y))"
Check ($origin.Y -ge 0) "a maximized window keeps its first row on screen"
Shot $h (Join-Path $OutDir 'maximized.png')
$cw, $ch = Client-Size $h
$maxRow = @()
for ($xx = $cw - 1; $xx -ge [int]($cw * 0.5); $xx--) { $maxRow += [W]::Hit($h, $xx, [Math]::Max($yc - 4, 2)) }
$maxX2 = $cw - 1 - [Array]::IndexOf($maxRow, 9)
Check ([W]::Hit($h, [int]($cw * 0.6), 2) -ne 12) "no top resize edge while maximized"
[W]::NcClick($h, $maxX2, [Math]::Max($yc - 4, 2), 9)
Start-Sleep -Seconds 2
Check (-not [W]::IsZoomed($h)) "clicking it again restores"

# Close through the caption button: the editor's normal close path.
$cw, $ch = Client-Size $h
[W]::NcClick($h, $cw - 2, $yc, 20)
$exited = $p.WaitForExit(30000)
Check $exited "clicking the close button closes the editor"
if (-not $exited) { Stop-Process -Id $p.Id -Force }

# --------------------------------------------------------------------------
Write-Host "== Menu bar hidden: the tab row is the title bar =="
$config = Join-Path $OutDir 'menu-hidden.json'
'{ "editor": { "show_menu_bar": false } }' | Set-Content -Path $config -Encoding utf8
$p = Start-Fresh 'tabs' @('--config', "`"$config`"")
$h = $p.MainWindowHandle
[W]::GetWindowRect($h, [ref]$wr) | Out-Null
$origin = [W]::ToScreen($h, 0, 0)
$cw, $ch = Client-Size $h
Write-Host "  window top: $($wr.Top); client origin y: $($origin.Y); client size: ${cw}x${ch}"
Check ($origin.Y -eq $wr.Top) "with the menu hidden the caption is still integrated (the tab row)"
$column = @()
for ($y = 0; $y -lt 60; $y++) { $column += [W]::Hit($h, [int]($cw * 0.6), $y) }
$yt = [Array]::IndexOf($column, 2)
Check ($yt -ge 0) "the tab row's empty background drags the window"
if ($yt -lt 0) { $yt = 12 }
$right = Runs $h $yt ($cw - 1) -1 ([int]($cw * 0.5)) $cw
Write-Host ("  hit codes right-to-left at y=${yt}: " + (Show-Runs $right))
Check (($right -join ',').StartsWith('20,9,8,2')) "caption buttons at the tab row's right end"
$left = Runs $h $yt 0 1 0 ([int]($cw * 0.3))
Write-Host ("  hit codes left-to-right at y=${yt}: " + (Show-Runs $left))
# The menu's labels run past 30% of the width with no long gap; a single tab
# is followed by caption. So this also shows the row is tabs, not the menu.
Check (($left -join ',').StartsWith('2,1,2')) "the logo, then the first tab as client area, then caption: row 0 is the tab row"
$green = Green-Pixels $h 48 30
Write-Host "  green pixels in the top-left corner: $green"
Check ($green -gt 20) "the logo is drawn at the top-left of the tab row"
Shot $h (Join-Path $OutDir 'tabs-as-title-bar.png')
# Maximized, so the whole row (buttons included) is on the runner's screen.
$tx = $cw - 1
while ($tx -gt 0 -and [W]::Hit($h, $tx, $yt) -ne 9) { $tx-- }
[W]::NcClick($h, $tx, $yt, 9)
Start-Sleep -Seconds 2
Check ([W]::IsZoomed($h)) "the tab row's maximize button maximizes"
Shot $h (Join-Path $OutDir 'tabs-as-title-bar-maximized.png')
$cw, $ch = Client-Size $h
[W]::NcClick($h, $cw - 2, $yt, 20)
$exited = $p.WaitForExit(30000)
Check $exited "the close button closes the editor from the tab row too"
if (-not $exited) { Stop-Process -Id $p.Id -Force }

# --------------------------------------------------------------------------
Write-Host "== System title bar (FRESH_GUI_SYSTEM_TITLE_BAR=1) =="
$env:FRESH_GUI_SYSTEM_TITLE_BAR = '1'
try {
    $p = Start-Fresh 'system'
    $h = $p.MainWindowHandle
    [W]::GetWindowRect($h, [ref]$wr) | Out-Null
    $origin = [W]::ToScreen($h, 0, 0)
    Write-Host "  window top: $($wr.Top); client origin y: $($origin.Y)"
    Check (($origin.Y - $wr.Top) -ge 20) "the opt-out keeps the system caption above the client area"
    $cw, $ch = Client-Size $h
    Check ([W]::Hit($h, [int]($cw * 0.6), 10) -eq 1) "the menu row is plain client area"
    Shot $h (Join-Path $OutDir 'system.png')
    $p.CloseMainWindow() | Out-Null
    if (-not $p.WaitForExit(30000)) { Stop-Process -Id $p.Id -Force }
}
finally {
    Remove-Item Env:FRESH_GUI_SYSTEM_TITLE_BAR
}

# --------------------------------------------------------------------------
if ($failures.Count -gt 0) {
    Write-Host ""
    Write-Host "$($failures.Count) check(s) failed:"
    $failures | ForEach-Object { Write-Host "  - $_" }
    exit 1
}
Write-Host ""
Write-Host "All title bar checks passed."
