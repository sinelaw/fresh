# Reproduction scenarios for Windows dev-container bugs, run against the test
# binaries the workflow built (.github/workflows/windows-devcontainer-repro.yml).
# Edit this file to try another scenario: a push that changes only scripts
# reuses the cached binaries and runs in a few minutes.
param([string]$Bin = 'repro-bin')

$ErrorActionPreference = 'Continue'
$PSNativeCommandUseErrorActionPreference = $false
$repo = Resolve-Path "$PSScriptRoot\..\.."
$Bin = Resolve-Path (Join-Path $repo $Bin)
# Tests read plugin sources relative to the crate, as `cargo test` runs them.
$crate = Join-Path $repo 'crates\fresh-editor'
$results = [System.Collections.Generic.List[object]]::new()

function Invoke-Scenario {
    param([string]$Name, [string]$Exe, [string]$Filter, [string]$Expect = 'PASS')
    Write-Host "::group::$Name"
    Push-Location $crate
    & (Join-Path $Bin $Exe) $Filter --nocapture --test-threads=1 2>&1 | Out-Host
    $code = $LASTEXITCODE
    Pop-Location
    Write-Host '::endgroup::'
    $got = if ($code -eq 0) { 'PASS' } else { 'FAIL' }
    $results.Add([pscustomobject]@{ Scenario = $Name; Result = $got; Expected = $Expect })
}

# The registry PATH portable-pty builds a terminal's environment from.
$machineEnv = 'HKLM:\System\CurrentControlSet\Control\Session Manager\Environment'
function Set-MachinePath([string]$value) {
    Set-ItemProperty -Path $machineEnv -Name Path -Value $value
}

# 1. Fresh's terminal spawn path, for a program on the process PATH only.
Invoke-Scenario 'unit: terminal wrapper program on the process PATH only' `
    lib_tests.exe wrapper_program_on_the_process_path_only

# 2. The user-visible flow: attach (fake CLI on the process PATH, as the
#    harness puts it), then open the terminal.
Invoke-Scenario 'e2e: terminal after dev-container attach' `
    all_tests.exe devcontainer_terminal_e2e

# 3. Control: the attach itself, which resolves `docker` on the process PATH.
Invoke-Scenario 'control: attach only, no terminal' `
    all_tests.exe attach_via_fake_devcontainer_lands_container_authority

# 4. Control for the diagnosis: the same e2e with the fake `docker` also
#    first on the *registry* PATH. If the cause is the registry rebuild, this
#    passes even without a fix.
$saved = (Get-ItemProperty $machineEnv).Path
$dir = 'C:\repro-registry-docker'
New-Item -ItemType Directory -Force $dir | Out-Null
Copy-Item (Join-Path $repo 'target\debug\fake-devcontainer.exe') (Join-Path $dir 'docker.exe')
Set-MachinePath "$dir;$saved"
try {
    Invoke-Scenario 'control: e2e with the fake docker on the registry PATH too' `
        all_tests.exe devcontainer_terminal_e2e
} finally {
    Set-MachinePath $saved
}

Write-Host "`n===== Results"
$results | Format-Table -AutoSize | Out-String | Write-Host
if ($env:GITHUB_STEP_SUMMARY) {
    '| Scenario | Result |', '| --- | --- |' | Out-File $env:GITHUB_STEP_SUMMARY -Append
    $results | ForEach-Object { "| $($_.Scenario) | $($_.Result) |" } | Out-File $env:GITHUB_STEP_SUMMARY -Append
}
$failed = @($results | Where-Object Result -ne 'PASS').Count
exit $failed
