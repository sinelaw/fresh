# A Linux Docker Engine in WSL 2, reached by this machine's Windows
# `docker.exe` through a context named `wsl-linux`: the shape of Docker
# Desktop (Windows client, Linux engine in a WSL 2 VM), for scenarios that
# need a real Linux container. GitHub's Windows runners have Docker Engine
# for Windows containers only. Exits 0 once `docker --context wsl-linux`
# answers with a Linux server; the context is created, not made current.
$ErrorActionPreference = 'Continue'
$PSNativeCommandUseErrorActionPreference = $false
$distro = 'Ubuntu-24.04'
$port = 2375

function Distros { (wsl.exe -l -q 2>$null | Out-String) -replace "`0", '' }

wsl.exe --version 2>&1 | Out-String | ForEach-Object { $_ -replace "`0", '' } | Write-Host
if ((Distros) -notmatch [regex]::Escape($distro)) {
    Write-Host "installing $distro"
    wsl.exe --install -d $distro --no-launch --web-download 2>&1 | Out-String |
        ForEach-Object { $_ -replace "`0", '' } | Write-Host
}
if ((Distros) -notmatch [regex]::Escape($distro)) {
    # Older-format distros only install a launcher with --no-launch.
    $launcher = Get-Command ubuntu2404.exe -ErrorAction SilentlyContinue
    if ($launcher) {
        Write-Host "registering through $($launcher.Source)"
        & $launcher.Source install --root 2>&1 | Out-Host
    }
}
if ((Distros) -notmatch [regex]::Escape($distro)) {
    Write-Host "falling back to wsl --import of the Ubuntu WSL root filesystem"
    $tar = Join-Path $env:RUNNER_TEMP 'ubuntu-wsl.tar.gz'
    $dir = Join-Path $env:RUNNER_TEMP 'wsl-ubuntu'
    $urls = @(
        'https://cloud-images.ubuntu.com/wsl/releases/24.04/current/ubuntu-noble-wsl-amd64-wsl.rootfs.tar.gz',
        'https://cloud-images.ubuntu.com/wsl/releases/24.04/current/ubuntu-noble-wsl-amd64-24.04lts.rootfs.tar.gz'
    )
    foreach ($u in $urls) {
        try { Invoke-WebRequest $u -OutFile $tar -UseBasicParsing; Write-Host "downloaded $u"; break }
        catch { Write-Host "download $u failed: $_" }
    }
    if (Test-Path $tar) {
        New-Item -ItemType Directory -Force $dir | Out-Null
        wsl.exe --import $distro $dir $tar --version 2 2>&1 | Out-String |
            ForEach-Object { $_ -replace "`0", '' } | Write-Host
    }
}
wsl.exe -l -v 2>&1 | Out-String | ForEach-Object { $_ -replace "`0", '' } | Write-Host
if ((Distros) -notmatch [regex]::Escape($distro)) {
    Write-Host "no $distro distribution: no Linux engine"
    exit 1
}

function InWsl([string]$script) {
    wsl.exe -d $distro -u root -- bash -c $script 2>&1 | Out-Host
    return $LASTEXITCODE
}
$rc = InWsl 'uname -a; export DEBIAN_FRONTEND=noninteractive; command -v dockerd >/dev/null || { apt-get update -qq && apt-get install -y -qq docker.io >/dev/null; }; dockerd --version'
if ($rc -ne 0) { Write-Host "installing docker.io in $distro failed ($rc)"; exit 1 }
# Our own dockerd, listening on TCP too, not systemd's (if it runs one).
InWsl 'systemctl stop docker.socket docker 2>/dev/null; pkill dockerd 2>/dev/null; true' | Out-Null
$log = Join-Path $env:RUNNER_TEMP 'wsl-dockerd.log'
# Kept running (with the distro) by this wsl.exe for the rest of the job.
Start-Process wsl.exe -WindowStyle Hidden -RedirectStandardOutput $log -RedirectStandardError "$log.err" `
    -ArgumentList '-d', $distro, '-u', 'root', '--', 'dockerd', '-H', 'unix:///var/run/docker.sock', '-H', "tcp://0.0.0.0:$port"
$up = $false
for ($i = 0; $i -lt 60 -and -not $up; $i++) {
    Start-Sleep 2
    $os = docker -H "tcp://localhost:$port" version --format '{{.Server.Os}}' 2>$null
    $up = ($LASTEXITCODE -eq 0) -and ($os -eq 'linux')
}
if (-not $up) {
    Write-Host 'dockerd in WSL did not answer on localhost'
    Get-Content $log, "$log.err" -ErrorAction SilentlyContinue | Select-Object -Last 40 | Out-Host
    exit 1
}
docker context rm -f wsl-linux 2>$null | Out-Null
docker context create wsl-linux --docker "host=tcp://localhost:$port" | Out-Host
docker --context wsl-linux version --format 'client {{.Client.Version}} {{.Client.Os}} / server {{.Server.Version}} {{.Server.Os}}' | Out-Host
exit 0
