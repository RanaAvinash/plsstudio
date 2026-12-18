; Inno Setup script for the PLS Studio Windows installer.
; Build: iscc /DAppVersion=0.1.0 /DStage=..\stage /DOutDir=..\dist installer\plsstudio.iss
; Stage holds R\ (R with PLS Studio and its packages installed) and PLSStudio.cmd.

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
AppName=PLS Studio
AppVersion={#AppVersion}
AppVerName=PLS Studio {#AppVersion}
AppPublisher=PLS Studio
DefaultDirName={autopf}\PLS Studio
DefaultGroupName=PLS Studio
DisableProgramGroupPage=yes
; Installs for the current user without administrator rights; the dialog lets an admin install for everyone.
PrivilegesRequired=lowest
PrivilegesRequiredOverridesAllowed=dialog
ArchitecturesAllowed=x64compatible
ArchitecturesInstallIn64BitMode=x64compatible
OutputDir={#OutDir}
OutputBaseFilename=PLSStudio-{#AppVersion}-setup
SetupIconFile=plsstudio.ico
UninstallDisplayIcon={app}\plsstudio.ico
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
Source: "{#Stage}\PLSStudio.cmd"; DestDir: "{app}"; Flags: ignoreversion
Source: "plsstudio.ico"; DestDir: "{app}"; Flags: ignoreversion

[Icons]
Name: "{group}\PLS Studio"; Filename: "{app}\PLSStudio.cmd"; WorkingDir: "{userdocs}"; IconFilename: "{app}\plsstudio.ico"
Name: "{group}\Uninstall PLS Studio"; Filename: "{uninstallexe}"
Name: "{autodesktop}\PLS Studio"; Filename: "{app}\PLSStudio.cmd"; WorkingDir: "{userdocs}"; IconFilename: "{app}\plsstudio.ico"; Tasks: desktopicon

[Run]
Filename: "{app}\PLSStudio.cmd"; Description: "Start PLS Studio now"; WorkingDir: "{userdocs}"; Flags: postinstall nowait skipifsilent shellexec

[UninstallDelete]
Type: filesandordirs; Name: "{app}\R"
Type: filesandordirs; Name: "{app}\user-library"
