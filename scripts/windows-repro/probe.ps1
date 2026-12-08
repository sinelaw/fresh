# What a Windows runner offers for dev containers: Docker's mode, Linux
# container support (WSL2 / Hyper-V), and the PATHs a terminal sees.
$ErrorActionPreference = 'Continue'
$PSNativeCommandUseErrorActionPreference = $false

function Section($name) { Write-Host "`n===== $name" }

Section 'OS'
(Get-CimInstance Win32_OperatingSystem).Caption
[Environment]::OSVersion.VersionString

Section 'Virtualization'
$cs = Get-CimInstance Win32_ComputerSystem
"HypervisorPresent=$($cs.HypervisorPresent)"
"VirtualizationFirmwareEnabled=$((Get-CimInstance Win32_Processor | Select-Object -First 1).VirtualizationFirmwareEnabled)"

Section 'WSL'
wsl.exe --status 2>&1 | Out-String
wsl.exe -l -v 2>&1 | Out-String

Section 'docker'
where.exe docker 2>&1
docker version 2>&1
docker info --format 'OSType={{.OSType}} Isolation={{.Isolation}} Kernel={{.KernelVersion}}' 2>&1

Section 'Linux container attempt'
docker run --rm --platform linux/amd64 mcr.microsoft.com/hello-world 2>&1 | Select-Object -Last 3

Section 'PATH: this process'
$env:PATH -split ';'
Section 'PATH: registry, machine'
(Get-ItemProperty 'HKLM:\System\CurrentControlSet\Control\Session Manager\Environment').Path -split ';'
Section 'PATH: registry, user'
(Get-ItemProperty 'HKCU:\Environment' -ErrorAction SilentlyContinue).Path -split ';'

Section 'git, node'
where.exe git
node --version
npm --version
