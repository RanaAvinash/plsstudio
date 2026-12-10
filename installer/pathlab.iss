; Inno Setup script for the PathLab Windows installer.
; Build: iscc /DAppVersion=0.1.0 /DStage=..\stage /DOutDir=..\dist installer\pathlab.iss
; Stage holds R\ (R with PathLab and its packages installed) and PathLab.cmd.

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
AppName=PathLab
AppVersion={#AppVersion}
AppVerName=PathLab {#AppVersion}
AppPublisher=PathLab
DefaultDirName={autopf}\PathLab
DefaultGroupName=PathLab
DisableProgramGroupPage=yes
; Installs for the current user without administrator rights; the dialog lets an admin install for everyone.
PrivilegesRequired=lowest
PrivilegesRequiredOverridesAllowed=dialog
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
OutputDir={#OutDir}
OutputBaseFilename=PathLab-{#AppVersion}-setup
SetupIconFile=pathlab.ico
UninstallDisplayIcon={app}\pathlab.ico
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
Source: "{#Stage}\PathLab.cmd"; DestDir: "{app}"; Flags: ignoreversion
Source: "pathlab.ico"; DestDir: "{app}"; Flags: ignoreversion

[Icons]
Name: "{group}\PathLab"; Filename: "{app}\PathLab.cmd"; WorkingDir: "{userdocs}"; IconFilename: "{app}\pathlab.ico"
Name: "{group}\Uninstall PathLab"; Filename: "{uninstallexe}"
Name: "{autodesktop}\PathLab"; Filename: "{app}\PathLab.cmd"; WorkingDir: "{userdocs}"; IconFilename: "{app}\pathlab.ico"; Tasks: desktopicon

[Run]
Filename: "{app}\PathLab.cmd"; Description: "Start PathLab now"; WorkingDir: "{userdocs}"; Flags: postinstall nowait skipifsilent shellexec

[UninstallDelete]
Type: filesandordirs; Name: "{app}\R"
Type: filesandordirs; Name: "{app}\user-library"
