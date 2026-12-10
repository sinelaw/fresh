# Reproduction scenarios for Windows dev-container bugs, run against the test
# binaries the workflow built (.github/workflows/windows-devcontainer-checks.yml).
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

# A scenario still running after this long is stopped (with what it
# started) and counts as failed, so one hang does not keep the rest from
# running. The tests' own waits are open-ended by design (CONTRIBUTING.md).
$scenarioTimeoutMs = 5 * 60 * 1000

function Invoke-Scenario {
    param([string]$Name, [string]$Exe, [string]$Filter)
    Write-Host "::group::$Name"
    $p = Start-Process -FilePath (Join-Path $Bin $Exe) -WorkingDirectory $crate `
        -ArgumentList "$Filter --nocapture --test-threads=1" -NoNewWindow -PassThru
    # Keeps the process handle, without which ExitCode is never read.
    $null = $p.Handle
    if ($p.WaitForExit($scenarioTimeoutMs)) {
        $got = if ($p.ExitCode -eq 0) { 'PASS' } else { 'FAIL' }
    } else {
        taskkill /T /F /PID $p.Id | Out-Host
        $got = 'FAIL (timed out)'
    }
    Write-Host '::endgroup::'
    $results.Add([pscustomobject]@{ Scenario = $Name; Result = $got })
}

# The registry PATH portable-pty builds a terminal's environment from. It is
# read and written unexpanded (REG_EXPAND_SZ), so `%SystemRoot%`-style
# entries survive the restore. Scenario 4 changes this machine-wide setting:
# run this script only on a disposable runner.
$machineEnv = 'HKLM:\System\CurrentControlSet\Control\Session Manager\Environment'
function Get-MachinePath {
    (Get-Item $machineEnv).GetValue('Path', '', 'DoNotExpandEnvironmentNames')
}
function Set-MachinePath([string]$value) {
    Set-ItemProperty -Path $machineEnv -Name Path -Value $value -Type ExpandString
}

# 1. Fresh's terminal spawn path, for a program on the process PATH only.
Invoke-Scenario 'unit: terminal wrapper program on the process PATH only' `
    lib_tests.exe wrapper_program_on_the_process_path_only

# 2. The user-visible flow: attach (fake CLI on the process PATH, as the
#    harness puts it), then open the terminal.
Invoke-Scenario 'e2e: terminal after dev-container attach' `
    all_tests.exe devcontainer_terminal_e2e

# 3-5. Rebuild: a rebuild that skips Docker's build cache, the build log
#      streaming while `up` runs, and a cancel stopping `up` with what it
#      started (npm's `devcontainer.cmd` runs Node under `cmd.exe`).
Invoke-Scenario 'e2e: Rebuild Without Cache passes --build-no-cache' `
    all_tests.exe rebuild_without_cache_asks_the_cli_not_to_use_the_build_cache
Invoke-Scenario 'e2e: build log shows progress while up runs' `
    all_tests.exe build_log_shows_progress_while_up_runs
Invoke-Scenario 'e2e: cancel stops up and what it started' `
    all_tests.exe cancel_stops_up_and_what_it_started

# `up` must be seen to end while lifecycle hooks after `waitFor` still run
# (they hold whatever output handles reach them).
Invoke-Scenario 'e2e: up ends before hooks after waitFor' `
    all_tests.exe devcontainer_spec_conformance::wait_for_

# Discord reports (Windows host, Linux container):
#  - LSP URIs when the folder mounted at remoteWorkspaceFolder is a
#    subfolder of the one opened (`/app/app/src/lib.rs` "file not found");
#  - the plain layout, as a control for the same path translation;
#  - the terminal tab named after the host's `docker.exe`;
#  - the build log not following its newest line.
Invoke-Scenario 'LSP URIs under a workspaceMount (subfolder, parent, VM sources)' `
    all_tests.exe lsp_uris_follow_a_workspace_mount
Invoke-Scenario 'control: LSP URIs, workspace root mounted' `
    all_tests.exe goto_definition_translates_uris_between_host_and_container
Invoke-Scenario 'repro: terminal tab not named after the docker client' `
    all_tests.exe terminal_tab_after_attach_is_not_named_after_the_docker_client
Invoke-Scenario 'build log follows its newest line' `
    all_tests.exe build_log_follows_the_end_as_up_prints

# The editor itself at a keyboard, in a ConPTY (interactive.py): what the
# e2e tests above check, seen on its screen.
python -m pip install --quiet --disable-pip-version-check pywinpty pyte | Out-Host
function Invoke-Interactive {
    param([string]$Name, [string]$Scenario)
    Write-Host "::group::$Name"
    $p = Start-Process -FilePath python -WorkingDirectory $repo -NoNewWindow -PassThru -ArgumentList @(
        (Join-Path $PSScriptRoot 'interactive.py'),
        '--fresh', (Join-Path $Bin 'fresh.exe'),
        '--fake', (Join-Path $repo 'target\debug\fake-devcontainer.exe'),
        '--lsp-bin', (Join-Path $repo 'scripts\fake-lsp\bin'),
        $Scenario)
    $null = $p.Handle
    if ($p.WaitForExit($scenarioTimeoutMs)) {
        $got = if ($p.ExitCode -eq 0) { 'PASS' } else { 'FAIL' }
    } else {
        taskkill /T /F /PID $p.Id | Out-Host
        $got = 'FAIL (timed out)'
    }
    Write-Host '::endgroup::'
    $results.Add([pscustomobject]@{ Scenario = $Name; Result = $got })
}
Invoke-Interactive 'interactive: LSP paths under a subfolder workspaceMount' lsp-subfolder
Invoke-Interactive 'interactive: build log follows up' build-log
Invoke-Interactive 'interactive: a growing file followed, left, followed again' follow-file

# 6. Control: the attach itself, which resolves `docker` on the process PATH.
Invoke-Scenario 'control: attach only, no terminal' `
    all_tests.exe attach_via_fake_devcontainer_lands_container_authority

# 7. Control for the diagnosis: the same e2e with the fake `docker` also
#    first on the *registry* PATH. If the cause is the registry rebuild, this
#    passes even without a fix.
$saved = Get-MachinePath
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
