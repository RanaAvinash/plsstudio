; Inno Setup script for the Latentia Windows installer.
; Build: iscc /DAppVersion=0.1.0 /DStage=..\stage /DOutDir=..\dist installer\latentia.iss
; Stage holds R\ (R with Latentia and its packages installed) and Latentia.cmd.

#ifndef AppVersion
  #define AppVersion "0.1.0"
#endif
#ifndef Stage
  #define Stage "..\stage"
#endif
#ifndef OutDir
  #define OutDir "..\dist"
#endif

[Setup]
AppId={{6C1F5E0B-7A43-4C1E-9D0E-5B7B2F4A9C11}
AppName=Latentia
AppVersion={#AppVersion}
AppVerName=Latentia {#AppVersion}
AppPublisher=Latentia
DefaultDirName={autopf}\Latentia
DefaultGroupName=Latentia
DisableProgramGroupPage=yes
; Installs for the current user without administrator rights; the dialog lets an admin install for everyone.
PrivilegesRequired=lowest
PrivilegesRequiredOverridesAllowed=dialog
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
OutputDir={#OutDir}
OutputBaseFilename=Latentia-{#AppVersion}-setup
SetupIconFile=latentia.ico
UninstallDisplayIcon={app}\latentia.ico
Compression=lzma2/max
SolidCompression=yes
WizardStyle=modern
LicenseFile=license.txt

[Languages]
Name: "english"; MessagesFile: "compiler:Default.isl"

[Tasks]
Name: "desktopicon"; Description: "{cm:CreateDesktopIcon}"; GroupDescription: "{cm:AdditionalIcons}"

[Files]
Source: "{#Stage}\R\*"; DestDir: "{app}\R"; Flags: ignoreversion recursesubdirs createallsubdirs
Source: "{#Stage}\Latentia.cmd"; DestDir: "{app}"; Flags: ignoreversion
Source: "latentia.ico"; DestDir: "{app}"; Flags: ignoreversion

[Icons]
Name: "{group}\Latentia"; Filename: "{app}\Latentia.cmd"; WorkingDir: "{userdocs}"; IconFilename: "{app}\latentia.ico"
Name: "{group}\Uninstall Latentia"; Filename: "{uninstallexe}"
Name: "{autodesktop}\Latentia"; Filename: "{app}\Latentia.cmd"; WorkingDir: "{userdocs}"; IconFilename: "{app}\latentia.ico"; Tasks: desktopicon

[Run]
Filename: "{app}\Latentia.cmd"; Description: "Start Latentia now"; WorkingDir: "{userdocs}"; Flags: postinstall nowait skipifsilent shellexec

[UninstallDelete]
Type: filesandordirs; Name: "{app}\R"
Type: filesandordirs; Name: "{app}\user-library"
