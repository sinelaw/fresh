; Windows installer for the Fresh GUI (Inno Setup 6).
;
; Built by .github/workflows/gui-builds.yml from the same fresh-gui.exe and
; fresh-gui.com the portable zip ships:
;
;   iscc /DAppVersion=0.5.12 /DNumericVersion=0.5.12 ^
;        /DBinDir=C:\path\to\dir-with-fresh-gui.exe-and-fresh-gui.com ^
;        /DOutputDir=C:\out /DOutputBaseName=fresh-editor-gui-0.5.12-x86_64-setup ^
;        crates\fresh-gui\resources\windows\fresh-gui.iss
;
; It installs per user by default (no administrator prompt, into
; %LOCALAPPDATA%\Programs\Fresh); the first page offers an all-users install
; instead. Installing a newer version over an older one upgrades it in place,
; and uninstalling leaves the user's settings alone (they live under
; %APPDATA%, which nothing here touches).
;
; Silent install, for scripts and package managers:
;   fresh-editor-gui-VERSION-x86_64-setup.exe /VERYSILENT /SUPPRESSMSGBOXES /CURRENTUSER

#ifndef AppVersion
  #error Define AppVersion, e.g. /DAppVersion=0.5.12
#endif
#ifndef NumericVersion
  #error Define NumericVersion (AppVersion without any pre-release suffix), e.g. /DNumericVersion=0.5.12
#endif
#ifndef BinDir
  #error Define BinDir: the directory holding fresh-gui.exe and fresh-gui.com
#endif
#ifndef OutputDir
  #define OutputDir "."
#endif
#ifndef OutputBaseName
  #define OutputBaseName "fresh-editor-gui-" + AppVersion + "-x86_64-setup"
#endif

#define AppName "Fresh"
#define AppExe "fresh-gui.exe"
; The same id the running process sets (crates/fresh-gui/src/platform.rs), so
; the Start Menu shortcut, a pinned taskbar icon and the open window group.
#define AppUserModelId "dev.getfresh.Fresh"

[Setup]
; Never change AppId: it is how a newer installer finds and upgrades an older
; install instead of installing a second copy beside it.
AppId={{FDA2A0D8-7990-42FE-AAB8-C5B632CF1566}
AppName={#AppName}
AppVersion={#AppVersion}
AppVerName={#AppName} {#AppVersion}
AppPublisher=Fresh
AppPublisherURL=https://getfresh.dev
AppSupportURL=https://github.com/sinelaw/fresh/issues
AppUpdatesURL=https://github.com/sinelaw/fresh/releases
VersionInfoVersion={#NumericVersion}
VersionInfoProductName={#AppName}
VersionInfoDescription={#AppName} {#AppVersion} Setup
DefaultDirName={autopf}\{#AppName}
DefaultGroupName={#AppName}
DisableProgramGroupPage=yes
DisableDirPage=auto
PrivilegesRequired=lowest
PrivilegesRequiredOverridesAllowed=dialog commandline
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
MinVersion=10.0
UninstallDisplayName={#AppName}
UninstallDisplayIcon={app}\{#AppExe}
SetupIconFile=..\..\..\..\docs\icons\windows\app.ico
WizardStyle=modern
Compression=lzma2/max
SolidCompression=yes
; PATH and the "Open with" entries: tell Explorer and new shells about them.
ChangesEnvironment=yes
ChangesAssociations=yes
; A running Fresh holds its exe open; offer to close it rather than fail.
CloseApplications=yes
RestartApplications=no
OutputDir={#OutputDir}
OutputBaseFilename={#OutputBaseName}

[Tasks]
Name: "desktopicon"; Description: "{cm:CreateDesktopIcon}"; GroupDescription: "{cm:AdditionalIcons}"; Flags: unchecked
Name: "addtopath"; Description: "Add Fresh to PATH (open files from a terminal with ""fresh-gui FILE"")"; GroupDescription: "Integration:"
Name: "contextmenu"; Description: "Add ""Open with Fresh"" to the Explorer right-click menu"; GroupDescription: "Integration:"; Flags: unchecked

[Files]
Source: "{#BinDir}\fresh-gui.exe"; DestDir: "{app}"; Flags: ignoreversion
; Console launcher (#2965): `fresh-gui` typed in cmd or PowerShell resolves to
; the .com first, which runs fresh-gui.exe and waits for it.
Source: "{#BinDir}\fresh-gui.com"; DestDir: "{app}"; Flags: ignoreversion

[Icons]
Name: "{autoprograms}\{#AppName}"; Filename: "{app}\{#AppExe}"; Parameters: "--gui"; AppUserModelID: "{#AppUserModelId}"
Name: "{autodesktop}\{#AppName}"; Filename: "{app}\{#AppExe}"; Parameters: "--gui"; AppUserModelID: "{#AppUserModelId}"; Tasks: desktopicon

[Registry]
; Win+R "fresh-gui", and `start fresh-gui` from any shell.
Root: HKA; Subkey: "Software\Microsoft\Windows\CurrentVersion\App Paths\{#AppExe}"; ValueType: string; ValueName: ""; ValueData: "{app}\{#AppExe}"; Flags: uninsdeletekey
; Offer Fresh in "Open with" for every file type, without claiming any.
Root: HKA; Subkey: "Software\Classes\Applications\{#AppExe}"; ValueType: string; ValueName: "FriendlyAppName"; ValueData: "{#AppName}"; Flags: uninsdeletekey
Root: HKA; Subkey: "Software\Classes\Applications\{#AppExe}\DefaultIcon"; ValueType: string; ValueName: ""; ValueData: """{app}\{#AppExe}"",0"
Root: HKA; Subkey: "Software\Classes\Applications\{#AppExe}\shell\open\command"; ValueType: string; ValueName: ""; ValueData: """{app}\{#AppExe}"" --gui ""%1"""
; Right-click "Open with Fresh" on files, on folders, and inside a folder.
Root: HKA; Subkey: "Software\Classes\*\shell\Fresh"; ValueType: string; ValueName: ""; ValueData: "Open with Fresh"; Tasks: contextmenu; Flags: uninsdeletekey
Root: HKA; Subkey: "Software\Classes\*\shell\Fresh"; ValueType: string; ValueName: "Icon"; ValueData: """{app}\{#AppExe}"",0"; Tasks: contextmenu
Root: HKA; Subkey: "Software\Classes\*\shell\Fresh\command"; ValueType: string; ValueName: ""; ValueData: """{app}\{#AppExe}"" --gui ""%1"""; Tasks: contextmenu
Root: HKA; Subkey: "Software\Classes\Directory\shell\Fresh"; ValueType: string; ValueName: ""; ValueData: "Open with Fresh"; Tasks: contextmenu; Flags: uninsdeletekey
Root: HKA; Subkey: "Software\Classes\Directory\shell\Fresh"; ValueType: string; ValueName: "Icon"; ValueData: """{app}\{#AppExe}"",0"; Tasks: contextmenu
Root: HKA; Subkey: "Software\Classes\Directory\shell\Fresh\command"; ValueType: string; ValueName: ""; ValueData: """{app}\{#AppExe}"" --gui ""%1"""; Tasks: contextmenu
Root: HKA; Subkey: "Software\Classes\Directory\Background\shell\Fresh"; ValueType: string; ValueName: ""; ValueData: "Open with Fresh"; Tasks: contextmenu; Flags: uninsdeletekey
Root: HKA; Subkey: "Software\Classes\Directory\Background\shell\Fresh"; ValueType: string; ValueName: "Icon"; ValueData: """{app}\{#AppExe}"",0"; Tasks: contextmenu
Root: HKA; Subkey: "Software\Classes\Directory\Background\shell\Fresh\command"; ValueType: string; ValueName: ""; ValueData: """{app}\{#AppExe}"" --gui ""%V"""; Tasks: contextmenu

[Run]
Filename: "{app}\{#AppExe}"; Parameters: "--gui"; Description: "{cm:LaunchProgram,{#AppName}}"; Flags: nowait postinstall skipifsilent

[Code]
// PATH: the user's PATH for a per-user install, the system PATH for an
// all-users one. Inno Setup has no built-in task for it, and a plain
// [Registry] entry could add the directory but never take it out again.

const
  UserEnvKey = 'Environment';
  SystemEnvKey = 'SYSTEM\CurrentControlSet\Control\Session Manager\Environment';

function EnvRoot: Integer;
begin
  if IsAdminInstallMode then
    Result := HKEY_LOCAL_MACHINE
  else
    Result := HKEY_CURRENT_USER;
end;

function EnvKey: String;
begin
  if IsAdminInstallMode then
    Result := SystemEnvKey
  else
    Result := UserEnvKey;
end;

procedure AddToPath(Dir: String);
var
  Paths: String;
begin
  if not RegQueryStringValue(EnvRoot, EnvKey, 'Path', Paths) then
    Paths := '';
  if Pos(';' + Uppercase(Dir) + ';', ';' + Uppercase(Paths) + ';') > 0 then
    exit;
  if (Paths <> '') and (Copy(Paths, Length(Paths), 1) <> ';') then
    Paths := Paths + ';';
  RegWriteExpandStringValue(EnvRoot, EnvKey, 'Path', Paths + Dir);
end;

procedure RemoveFromPath(Dir: String);
var
  Paths: String;
  P: Integer;
begin
  if not RegQueryStringValue(EnvRoot, EnvKey, 'Path', Paths) then
    exit;
  // Sentinels on both ends, so the first and last entries match like the rest.
  Paths := ';' + Paths + ';';
  P := Pos(';' + Uppercase(Dir) + ';', Uppercase(Paths));
  if P = 0 then
    exit;
  Delete(Paths, P, Length(Dir) + 1);
  Paths := Copy(Paths, 2, Length(Paths) - 2);
  RegWriteExpandStringValue(EnvRoot, EnvKey, 'Path', Paths);
end;

procedure CurStepChanged(CurStep: TSetupStep);
begin
  if (CurStep = ssPostInstall) and WizardIsTaskSelected('addtopath') then
    AddToPath(ExpandConstant('{app}'));
end;

procedure CurUninstallStepChanged(CurUninstallStep: TUninstallStep);
begin
  if CurUninstallStep = usPostUninstall then
    RemoveFromPath(ExpandConstant('{app}'));
end;
