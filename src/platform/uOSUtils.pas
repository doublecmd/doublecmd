{
    Double Commander
    -------------------------------------------------------------------------
    This unit contains platform depended functions.

    Copyright (C) 2006-2026 Alexander Koblov (alexx2000@mail.ru)

    This program is free software; you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation; either version 2 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program. If not, see <http://www.gnu.org/licenses/>.
}

unit uOSUtils;
 
{$mode delphi}

{$IFDEF DARWIN}
{$modeswitch objectivec1}
{$ENDIF}

interface

uses
    SysUtils, Classes, Process, LCLType, uDrive, DCBasicTypes, uFindEx
    {$IF DEFINED(UNIX)}
    , DCFileAttributes
      {$IFDEF DARWIN}
      , MacOSAll, CocoaAll, DCDarwin, uDarwinFile
      {$ENDIF}
    {$ENDIF}
    ;
    
const
  CnstUserCommand = '{command}';

  {$IF DEFINED(MSWINDOWS)}
  faFolder = faDirectory;
  ReversePathDelim = '/';
  RunTermCmd = 'cmd.exe';  // default terminal
  RunTermParams = '';
  RunInTermStayOpenCmd = 'cmd.exe'; // default run in terminal command AND Stay open after command
  RunInTermStayOpenParams = '/K {command}';
  RunInTermCloseCmd = 'cmd.exe'; // default run in terminal command AND Close after command
  RunInTermCloseParams = '/C {command}';
  fmtCommandPath = '%s>';
  MonoSpaceFont = 'Courier New';
  {$ELSEIF DEFINED(UNIX)}
  faFolder = S_IFDIR;
  ReversePathDelim = '\';
  {$IF DEFINED(DARWIN)}
  // default terminal
  RunTermCmd: String = '/Applications/Utilities/Terminal.app';
  // it's more suitable than %D, especially in Stash, iCloud, SearchResult etc.
  RunTermParams = '%d0';
  RunInTermStayOpenCmd = '%COMMANDER_PATH%/scripts/terminal.sh'; // default run in terminal command AND Stay open after command
  RunInTermStayOpenParams = '{command}';
  RunInTermCloseCmd = ''; // default run in terminal command AND Close after command
  RunInTermCloseParams = '';
  MonoSpaceFont = 'Monaco';
  {$ELSEIF DEFINED(HAIKU)}
  RunTermCmd: String = 'Terminal';  // default terminal
  RunTermParams: String = '-w %D';
  RunInTermStayOpenCmd: String = ''; // default run in terminal command AND Stay open after command
  RunInTermStayOpenParams: String = '';
  RunInTermCloseCmd: String = ''; // default run in terminal command AND Close after command
  RunInTermCloseParams: String = '';
  MonoSpaceFont = 'Noto Sans Mono';
  {$ELSE}
  RunTermCmd: String = 'xterm';  // default terminal
  RunTermParams: String = '';
  RunInTermStayOpenCmd: String = 'xterm'; // default run in terminal command AND Stay open after command
  RunInTermStayOpenParams: String = '-e sh -c ''{command}; echo -n Press ENTER to exit... ; read a''';
  RunInTermCloseCmd: String = 'xterm'; // default run in terminal command AND Close after command
  RunInTermCloseParams: String = '-e sh -c {command}';
  MonoSpaceFont: String = 'Monospace';
  {$ENDIF}
  fmtCommandPath = '[%s]$:';
  {$ENDIF}

  termStayOpen=True;
  termClose=False;
type
  tTerminalEndindMode = boolean;

  EInvalidCommandLine = class(Exception);
  EInvalidQuoting = class(EInvalidCommandLine)
    constructor Create; reintroduce;
  end;

{$IF DEFINED(MSWINDOWS) and DEFINED(FPC_HAS_CPSTRING)}
  NativeString = UnicodeString;
{$ELSE}
  NativeString = String;
{$ENDIF}

function NtfsHourTimeDelay(const SourceName, TargetName: String): Boolean;
function FileIsLinkToFolder(const FileName: String; out LinkTarget: String): Boolean;
function FileIsLinkToDirectory(const FileName: String; Attr: TFileAttrs): Boolean;
{en
   Execute command line
}
function ExecCmdFork(sCmd: String): Boolean;
{en
   Execute external commands
   @param(sCmd The executable)
   @param(sParams The optional parameters)
   @param(sStartPath The initial working directory)
   @param(bShowCommandLinePriorToExecute Flag indicating if we want the user to be prompted at the very last
                                         seconds prior to launch execution by offering a dialog window where
                                         he can adjust/confirm the three above parameters.)
   @param(bTerm Flag indicating if it should be launch through terminal)
   @param(bKeepTerminalOpen Value indicating the type of terminal to use (closed at the end, remain opened, etc.))
}
function ExecCmdFork(sCmd: String; sParams: String; sStartPath: String = ''; bShowCommandLinePriorToExecute: Boolean = False;
                     bTerm: Boolean = False; bKeepTerminalOpen: tTerminalEndindMode = termStayOpen): Boolean;
{en
   Opens a file or URL in the user's preferred application
   @param(URL File name or URL)
   @returns(The function returns @true if successful, @false otherwise)
}
function ShellExecute(URL: String): Boolean;
function GetDiskFreeSpace(const Path : String; out FreeSize, TotalSize : Int64) : Boolean;
{en
   Get maximum file size for a mounted file system
   @param(Path The pathname of any file within the mounted file  system)
   @returns(The maximum file size for a mounted file system)
}
function GetDiskMaxFileSize(const Path : String) : Int64;

function GetTempFolder: String;

{ Similar to "GetTempFolder" but that we can unilaterally delete at the end when closin application}
function GetTempFolderDeletableAtTheEnd: String;
procedure DeleteTempFolderDeletableAtTheEnd;

{en
   Get the system specific self extracting archive extension
   @returns(Self extracting archive extension)
}
function GetSfxExt: String;

function IsAvailable(Drive: PDrive; TryMount: Boolean = True) : Boolean;
function GetShell : String;
{en
   Formats parameters which will execute Command via shell.
}
procedure FormatShell(Process: TProcess; const Command: String);
{en
   Convert file name to system encoding, if name can not be represented in
   current locale then use short file name under Windows.
}
function mbFileNameToSysEnc(const LongPath: String): String;
{en
   Converts file name to native representation
}
function mbFileNameToNative(const FileName: String): NativeString; inline;

function AccessDenied(LastError: Integer): Boolean; inline;

procedure FixFormIcon(Handle: LCLType.HWND);
procedure HideConsoleWindow;
procedure FixDateNamesToUTF8;

function ParamStrU(Param: Integer): String; overload;
function ParamStrU(const Param: String): String; overload;

{en
   Get process current directory
}
function GetCurrentDirectory(Process: THandle): String;

{en
  Get the current username of the current session
}
function GetCurrentUserName : String;

{en
  Get the current machine name
}
function GetComputerNetName: String;

{en
regarding the Memory Resources Management related to Threads in Lazarus GUI Applications：
1. in the Main Thread, Lazarus already handles the periodic release of memory resources
   within the event loop; it is managed by the corresponding WidgetSet and requires no
   intervention from the APP itself.
2. for threads created by the APP, however, FPC and Lazarus do not and can not provide
   such a facility. therefore, the APP bears the responsibility for resource management
   regarding the threads it creates.
3. for example, on macOS, a large number of features rely — directly or indirectly —
   on `NSAutoreleasePool` for memory deallocation. if these functions are called
   in the thread created by the APP itself, the APP must manage the `NSAutoreleasePool`.
   based on the thread lifecycle, there are two scenarios:
(1) for short-lived threads, resources only need to be marked once at the start of
    the thread and released once at the end of the thread.
(2) for long-running threads, it is not sufficient to release resources only once
    at the end of execution. since no resources are freed throughout the entire duration
    of the thread's process, this results in memory leaks.
    therefore, the APP must periodically release resources while the thread is still running.
4. several situations currently existing with DC
(1) the thread utilizes APIs based on `Autorelease`, and it is long-running.
    consequently, resources must be marked and cleaned up periodically.
    eg. TFunctionThread. the lifecycle of a `TFunctionThread` is typically as long as
    that of its corresponding Tab; and it utilizes APIs based on `Autorelease`.
(2) the thread often spawn a wide range of functions, making it difficult to determine
    whether any APIs relying on `Autorelease` are being used. its lifespans vary
    — though generally not very long — so they are handled via a one-time marking
    and cleanup process.
    eg. TOperationThread. its primary purpose is to execute the corresponding `Operation`.
    the lifecycle of an `Operation` varies in duration depending on the specific task,
    but it generally concludes within a finite time. the actual work is distributed
    across dozens of specific subclasses of `Operation`.
(3) the thread does not currently utilizes APIs based on `Autorelease`, so no
    resource manage is being added.
    eg. TPollThread. it's a long-running thread with a lifecycle matching that of
    the DC instance; however, it currently does not appear to be utilizing any
    APIs based on `Autorelease`.
    there are other similar examples, such as:
       TSyncDirsCheckContentThread
       TFileSystemWatcherImpl
       TSimpleDarwinFSWatcher
       TThread.ExecuteInThread(), currently, the primary objective is to obtain disk space stat.
}
function NotifyPlatformMarkResources: PtrUInt; inline;
procedure NotifyPlatformCleanupResources(const context: PtrUInt); inline;

function ReadQuarantine(const FileName: String): String;
function WriteQuarantine(const FileName: String; Value: String; Attr: TFileAttrs): Boolean;

implementation

uses
  StrUtils, uFileProcs, FileUtil, uDCUtils, DCOSUtils, DCStrUtils, uGlobs, uLng,
  fConfirmCommandLine, uLog, DCConvertEncoding, LazUTF8
  {$IF DEFINED(MSWINDOWS)}
  , Windows, Shlwapi, WinRT.Classes, uMyWindows, JwaWinNetWk,
    uShlObjAdditional, DCWindows, uNetworkThread, uClipboard
  {$ENDIF}
  {$IF DEFINED(UNIX)}
  , BaseUnix, Unix, uMyUnix, dl
    {$IF NOT DEFINED(DARWIN) and NOT DEFINED(HAIKU)}
  , uGio, uClipboard, uXdg, uKde
    {$ENDIF}
    {$IF DEFINED(LINUX)}
  , DCUnix, uMyLinux, uFlatpak
    {$ENDIF}
  {$ENDIF}
  ;

function FileIsLinkToFolder(const FileName: String; out
  LinkTarget: String): Boolean;
{$IF DEFINED(MSWINDOWS)}
begin
  Result:= False;
  if LowerCase(ExtractOnlyFileExt(FileName)) = 'lnk' then
    Result:= SHFileIsLinkToFolder(FileName, LinkTarget);
end;
{$ELSEIF DEFINED(DARWIN)}
begin
  Result:= TDarwinFileUtil.resolveAlias(FileName, LinkTarget);
  if Result then
    Result:= mbDirectoryExists(LinkTarget);
end;
{$ELSEIF DEFINED(UNIX)}
begin
  Result:= False;
  if LowerCase(ExtractOnlyFileExt(FileName)) = 'desktop' then
    Result:= uMyUnix.FileIsLinkToFolder(FileName, LinkTarget);
end;
{$ENDIF}

function ExecCmdFork(sCmd, sParams, sStartPath:String; bShowCommandLinePriorToExecute, bTerm : Boolean; bKeepTerminalOpen: tTerminalEndindMode) : Boolean;
{$IFDEF UNIX}
var
  Index: Integer;
  sCommand : String;
  Args : TDynamicStringArray;
  bFlagKeepGoing: boolean = True;
begin
  Result:= False;

  if bShowCommandLinePriorToExecute then
    bFlagKeepGoing:= ConfirmCommandLine(sCmd, sParams, sStartPath);

  if bTerm then
  begin
    sCommand := ConcatenateStrWithSpace(sCmd, sParams);

    if bKeepTerminalOpen = termStayOpen then
    begin
      sCmd := gRunInTermStayOpenCmd;
      sParams := gRunInTermStayOpenParams;
    end
    else begin
      sCmd := gRunInTermCloseCmd;
      sParams := gRunInTermCloseParams;
    end;

    sCmd := ReplaceEnvVars(sCmd);
  end;

  if bFlagKeepGoing then
  begin
    if (log_commandlineexecution in gLogOptions) then logWrite(rsMsgLogExtCmdLaunch+': '+rsSimpleWordFilename+'='+sCmd+' / '+rsSimpleWordParameter+'='+sParams+' / '+rsSimpleWordWorkDir+'='+sStartPath);

    if sCmd = EmptyStr then Exit(False);

    sCmd := UTF8ToSys(sCmd);
    SplitCommandArgs(UTF8ToSys(sParams), Args);

    if bTerm then
    begin
      for Index:= 0 to High(Args) do
      begin
        if Pos(CnstUserCommand, Args[Index]) > 0 then
        begin
          Args[Index] := StringReplace(Args[Index], CnstUserCommand, sCommand, []);
          Break;
        end;
      end;
    end;

    Result := ExecuteCommand(sCmd, Args, sStartPath);

    if (log_commandlineexecution in gLogOptions) then
    begin
      if Result then
        logWrite(rsMsgLogExtCmdResult + ': ' + rsSimpleWordResult + '=' + rsSimpleWordSuccessExcla + ' / ' + rsSimpleWordFilename + '=' + sCmd + ' / ' + rsSimpleWordParameter + '=' + sParams + ' / ' + rsSimpleWordWorkDir + '=' + sStartPath)
      else
        logWrite(rsMsgLogExtCmdResult + ': ' + rsSimpleWordResult + '=' + rsSimpleWordFailedExcla + ' / ' + rsSimpleWordFilename + '=' + sCmd + ' / ' + rsSimpleWordParameter + '=' + sParams + ' / ' + rsSimpleWordWorkDir + '=' + sStartPath);
    end;
  end
  else
  begin
    Result := True;
  end;
end;
{$ELSE}
var
  wFileName, wParams, wStartPath: WideString;
  bFlagKeepGoing: boolean = True;
  ExecutionResult:HINST;
begin
  sStartPath:= RemoveQuotation(sStartPath);

  if sStartPath = '' then
    sStartPath:= mbGetCurrentDir;

  if not bTerm then
    sCmd:= NormalizePathDelimiters(sCmd);

  if bShowCommandLinePriorToExecute then
    bFlagKeepGoing:= ConfirmCommandLine(sCmd, sParams, sStartPath);

  if bTerm then
  begin
    sCmd := ConcatenateStrWithSpace(sCmd, sParams);

    if bKeepTerminalOpen = termStayOpen then
    begin
      sParams:= StringReplace(gRunInTermStayOpenParams, '{command}', QuoteFilenameIfNecessary(sCmd) , [rfIgnoreCase]);
      sCmd := gRunInTermStayOpenCmd;
    end
    else begin
      sParams:= StringReplace(gRunInTermCloseParams, '{command}', QuoteFilenameIfNecessary(sCmd) , [rfIgnoreCase]);
      sCmd := gRunInTermCloseCmd;
    end;
  end;

  if bFlagKeepGoing then
  begin
    wFileName:= CeUtf8ToUtf16(sCmd);
    wParams:= CeUtf8ToUtf16(sParams);
    wStartPath:= CeUtf8ToUtf16(sStartPath);

    if (log_commandlineexecution in gLogOptions) then logWrite(rsMsgLogExtCmdLaunch+': '+rsSimpleWordFilename+'='+sCmd+' / '+rsSimpleWordParameter+'='+sParams+' / '+rsSimpleWordWorkDir+'='+sStartPath);

    ExecutionResult:=ShellExecuteW(0, nil, PWChar(wFileName), PWChar(wParams), PWChar(wStartPath), SW_SHOW);

    if (log_commandlineexecution in gLogOptions) then logWrite(rsMsgLogExtCmdResult + ': ' + rsSimpleWordResult + '=' + ifThen((ExecutionResult > 32), rsSimpleWordSuccessExcla, IntToStr(ExecutionResult) + ':' + SysErrorMessage(ExecutionResult)) + ' / ' + rsSimpleWordFilename + '=' + sCmd + ' / ' + rsSimpleWordParameter + '=' + sParams + ' / ' + rsSimpleWordWorkDir + '=' + sStartPath);

    Result := (ExecutionResult > 32);
  end
  else
  begin
    result:=True; //User abort, so let's fake all things completed.
  end;
end;
{$ENDIF}

function FileIsLinkToDirectory(const FileName: String; Attr: TFileAttrs): Boolean;
{$IFDEF UNIX}
var
  Info: BaseUnix.Stat;
begin
  Result:= FPS_ISLNK(Attr) and (fpStat(UTF8ToSys(FileName), Info) >= 0) and FPS_ISDIR(Info.st_mode);
end;
{$ELSE}
begin
  Result:= FPS_ISLNK(Attr) and FPS_ISDIR(Attr);
end;
{$ENDIF}

function ExecCmdFork(sCmd: String): Boolean;
{$IFDEF UNIX}
var
  Command: String;
  Args : TDynamicStringArray;
begin
  SplitCmdLine(sCmd, Command, Args);

  if (log_commandlineexecution in gLogOptions) then logWrite(rsMsgLogExtCmdLaunch + ': ' + rsSimpleWordCommand + '=' + sCmd);

  Result:= ExecuteCommand(Command, Args, EmptyStr);

  if (log_commandlineexecution in gLogOptions) then
  begin
    if Result then
      logWrite(rsMsgLogExtCmdResult + ': ' + rsSimpleWordResult + '=' + rsSimpleWordSuccessExcla + ' / ' + rsSimpleWordCommand + '=' + sCmd)
    else
      logWrite(rsMsgLogExtCmdResult + ': ' + rsSimpleWordResult + '=' + rsSimpleWordFailedExcla + ' / ' + rsSimpleWordCommand + '=' + sCmd);
  end;
end;
{$ELSE}
var
  sFileName,
  sParams: String;
  ExecutionResult: HINST;
  wsStartPath: UnicodeString;
begin
  SplitCmdLine(sCmd, sFileName, sParams);
  wsStartPath:= CeUtf8ToUtf16(mbGetCurrentDir());
  sFileName:= NormalizePathDelimiters(sFileName);

  if (log_commandlineexecution in gLogOptions) then
    logWrite(rsMsgLogExtCmdLaunch + ': ' + rsSimpleWordFilename + '=' + sCmd + ' / ' + rsSimpleWordParameter + '=' + sParams);

  ExecutionResult := ShellExecuteW(0, nil, PWideChar(CeUtf8ToUtf16(sFileName)), PWideChar(CeUtf8ToUtf16(sParams)), PWideChar(wsStartPath), SW_SHOW);

  if (log_commandlineexecution in gLogOptions) then
  begin
    logWrite(rsMsgLogExtCmdResult + ': ' + rsSimpleWordResult + '=' + IfThen((ExecutionResult > 32), rsSimpleWordSuccessExcla, IntToStr(ExecutionResult) + ':' + SysErrorMessage(ExecutionResult)) + ' / ' + rsSimpleWordFilename + '=' + sCmd + ' / ' + rsSimpleWordParameter + '=' + sParams);
  end;

  Result := (ExecutionResult > 32);
end;
{$ENDIF}

function ShellExecute(URL: String): Boolean;
{$IF DEFINED(MSWINDOWS)}
var
  cchOut: DWORD;
  Return: HINST;
  wsFileName: UnicodeString;
  wsStartPath: UnicodeString;
  AppID, FileExt: UnicodeString;
begin
  URL:= NormalizePathDelimiters(URL);

  if CheckWin32Version(10) then
  begin
    cchOut:= MAX_PATH;
    SetLength(AppID, cchOut);
    FileExt:= CeUtf8ToUtf16(ExtractFileExt(URL));
    if (AssocQueryStringW(ASSOCF_NONE, ASSOCSTR_APPID,
                          PWideChar(FileExt), nil, PWideChar(AppID), @cchOut) = S_OK) then
    begin
      if cchOut > 0 then
      begin
        SetLength(AppID, cchOut - 1);
        // Special case Microsoft Photos
        if (AppID = 'Microsoft.Windows.Photos_8wekyb3d8bbwe!App') then
        begin
          // https://blogs.windows.com/windowsdeveloper/2024/06/03/microsoft-photos-migrating-from-uwp-to-windows-app-sdk/
          if CheckPhotosVersion(2024, 11050) then
          begin
            // Photos 2025.11010 and 2025.11020 had a bug:
            // it did not understand an URL-encoded file name
            if (not CheckPhotosVersion(2025, 0)) or CheckPhotosVersion(2025, 11030) then
            begin
              URL:= URIEncode(URL);
              URL:= StringReplace(URL, '%5C', '\', [rfReplaceAll]);
            end;
            URL:= 'ms-photos:viewer?fileName=' + URL;
          end
          // Microsoft Photos does not work correct
          // when process has administrator rights
          else if (IsUserAdmin <> dupAccept) then
          begin
            TLauncherThread.LaunchFileAsync(URL);
            Exit(True);
          end;
        end;
      end;
    end;
  end;
  wsFileName:= CeUtf8ToUtf16(URL);
  wsStartPath:= CeUtf8ToUtf16(mbGetCurrentDir());

  Return:= ShellExecuteW(0, nil, PWideChar(wsFileName), nil, PWideChar(wsStartPath), SW_SHOWNORMAL);
  if Return = SE_ERR_NOASSOC then
    Result:= ExecCmdFork('rundll32 shell32.dll OpenAs_RunDLL ' + QuoteDouble(URL))
  else begin
    Result:= Return > 32;
  end;
end;
{$ELSEIF DEFINED(DARWIN)}
var
  theFileNameCFRef: CFStringRef = nil;
  theFileNameUrlRef: CFURLRef = nil;
  theFileNameFSRef: FSRef;
begin
  Result:= False;
  try
    theFileNameCFRef:= CFStringCreateWithFileSystemRepresentation(nil, PAnsiChar(URL));
    theFileNameUrlRef:= CFURLCreateWithFileSystemPath(nil, theFileNameCFRef, kCFURLPOSIXPathStyle, False);
    if (CFURLGetFSRef(theFileNameUrlRef, theFileNameFSRef)) then
      begin
        Result:= (LSOpenFSRef(theFileNameFSRef, nil) = noErr);
      end;
  finally
    if Assigned(theFileNameCFRef) then
      CFRelease(theFileNameCFRef);
    if Assigned(theFileNameUrlRef) then
      CFRelease(theFileNameUrlRef);
  end;
end;
{$ELSE}
var
  sCmdLine: String;
begin
  Result:= False;

  if GetPathType(URL) = ptAbsolute then
    sCmdLine:= URL
  else begin
    sCmdLine:= IncludeTrailingPathDelimiter(mbGetCurrentDir);
    sCmdLine:= GetAbsoluteFileName(sCmdLine, URL)
  end;

  if FileIsUnixExecutable(sCmdLine) then
  begin
    Result:= ExecuteCommand(sCmdLine, [], mbGetCurrentDir);
  end
  else begin
  {$IF DEFINED(LINUX)}
  if (DesktopEnv = DE_FLATPAK) then
    Result:= FlatpakOpen(sCmdLine, False)
  else
  {$ENDIF}
  {$IF NOT DEFINED(HAIKU)}
    if (DesktopEnv = DE_KDE) and (HasKdeOpen = True) then
      Result:= KioOpen(sCmdLine) // Under KDE use "kioclient" to open files
    else if HasGio and (DesktopEnv <> DE_XFCE) then
      Result:= GioOpen(sCmdLine) // Under GNOME, Unity and LXDE use "GIO" to open files
    else
  {$ENDIF}
    begin
      sCmdLine:= GetDefaultAppCmd(sCmdLine);
      if Length(sCmdLine) > 0 then begin
        Result:= ExecCmdFork(sCmdLine);
      end;
    end;
  end;
end;
{$ENDIF}

(* Get Disk Free Space *)

function GetDiskFreeSpace(const Path : String; out FreeSize, TotalSize : Int64) : Boolean;
{$IFDEF UNIX}
var
  sbfs: TStatFS;
begin
  Result:= (fpStatFS(PAnsiChar(CeUtf8ToSys(Path)), @sbfs) = 0);
  if not Result then Exit;
{$IFDEF LINUX}
  if (sbfs.fstype = RAMFS_MAGIC) then
  begin
    Exit(GetFreeMem(FreeSize, TotalSize));
  end;
  if (sbfs.frsize > 0) then
  begin
    sbfs.bsize:= sbfs.frsize;
  end;
{$ENDIF}
  if (sbfs.blocks = 0) then Exit(False);
  FreeSize := (Int64(sbfs.bavail) * sbfs.bsize);
  TotalSize := (Int64(sbfs.blocks) * sbfs.bsize);
end;
{$ELSE}
var
  wPath: UnicodeString;
begin
  FreeSize := 0;
  TotalSize := 0;
  wPath:= UTF16LongName(Path);
  Result:= GetDiskFreeSpaceExW(PWideChar(wPath), FreeSize, TotalSize, nil);
end;
{$ENDIF}

function GetDiskMaxFileSize(const Path: String): Int64;
{$IFDEF UNIX}
const
  MSDOS_SUPER_MAGIC = $4d44;
var
  sbfs: TStatFS;
begin
  Result := High(Int64);
{$IF NOT DEFINED(HAIKU)}
  if (fpStatFS(PAnsiChar(CeUtf8ToSys(Path)), @sbfs) = 0) then
  begin
    {$IFDEF BSD}
    if (sbfs.ftype = MSDOS_SUPER_MAGIC) then
    {$ELSE}
    if (sbfs.fstype = MSDOS_SUPER_MAGIC) then
    {$ENDIF}
      Result:= $FFFFFFFF; // 4 Gb
  end;
{$ENDIF}
end;
{$ELSE}
var
 lpVolumeNameBuffer,
 lpFileSystemNameBuffer: array [0..255] of WideChar;
 lpMaximumComponentLength: DWORD = 0;
 lpFileSystemFlags: DWORD = 0;
begin
 Result := High(Int64);
 if GetVolumeInformationW(PWideChar(CeUtf8ToUtf16(ExtractFileDrive(Path)) + PathDelim),
                         lpVolumeNameBuffer, SizeOf(lpVolumeNameBuffer),
                         nil,
                         lpMaximumComponentLength,
                         lpFileSystemFlags,
                         lpFileSystemNameBuffer, SizeOf(lpFileSystemNameBuffer)) then
  begin
    if SameText(lpFileSystemNameBuffer, 'FAT') then
      Result:= $80000000 // 2 Gb
    else if SameText(lpFileSystemNameBuffer, 'FAT32') then
      Result:= $FFFFFFFF; // 4 Gb
  end;
end;
{$ENDIF}

function NtfsHourTimeDelay(const SourceName, TargetName: String): Boolean;
{$IFDEF MSWINDOWS}
var
 lpDummy: DWORD = 0;
 lpSourceFileSystem,
 lpTargetFileSystem: array [0..MAX_PATH] of WideChar;
begin
 Result:= False;
 if GetVolumeInformationW(PWideChar(CeUtf8ToUtf16(ExtractFileDrive(SourceName)) + PathDelim),
                          nil, 0, nil, lpDummy, lpDummy, lpSourceFileSystem, MAX_PATH) and
    GetVolumeInformationW(PWideChar(CeUtf8ToUtf16(ExtractFileDrive(TargetName)) + PathDelim),
                          nil, 0, nil, lpDummy, lpDummy, lpTargetFileSystem, MAX_PATH) then
  begin
    Result:= (SameText(lpSourceFileSystem, 'FAT32') and SameText(lpTargetFileSystem, 'NTFS')) or
             (SameText(lpTargetFileSystem, 'FAT32') and SameText(lpSourceFileSystem, 'NTFS'))
  end;
end;
{$ELSE}
begin
  Result:= False;
end;
{$ENDIF}

function GetShell : String;
{$IFDEF MSWINDOWS}
begin
  Result:= mbGetEnvironmentVariable('ComSpec');
end;
{$ELSE}
begin
  Result:= SysToUTF8(GetEnvironmentVariable('SHELL'));
end;
{$ENDIF}

procedure FormatShell(Process: TProcess; const Command: String);
const
  EXEC_CMD = {$IF DEFINED(MSWINDOWS)}'/C'{$ELSE}'-c'{$ENDIF};
begin
  Process.Executable:= GetShell;
  Process.Parameters.Add(EXEC_CMD);
  Process.Parameters.Add(Command);
end;

function GetTempFolder: String;
begin
  Result:= GetTempDir + '_dc';
  if not mbDirectoryExists(Result) then
    mbCreateDir(Result);
  Result:= Result + PathDelim;
end;

function GetTempFolderDeletableAtTheEnd: String;
begin
  Result:= GetTempDir + '_dc~~~';
  if not mbDirectoryExists(Result) then
    mbCreateDir(Result);
  Result:= Result + PathDelim;
end;

procedure DeleteTempFolderDeletableAtTheEnd;
var
  TempFolderName:string;
begin
  TempFolderName:= GetTempDir + '_dc~~~';
  if mbDirectoryExists(TempFolderName) then
    DelTree(TempFolderName);
end;

function GetSfxExt: String;
{$IFDEF MSWINDOWS}
begin
  Result:= '.exe';
end;
{$ELSE}
begin
  Result:= '.run';
end;
{$ENDIF}

function IsAvailable(Drive: PDrive; TryMount: Boolean): Boolean;
{$IF DEFINED(MSWINDOWS)}
var
  Drv: String;
  DriveLabel: String;
  wsLocalName, wsRemoteName: WideString;
begin
  Drv:= ExtractFileDrive(Drive^.Path) + PathDelim;

  // Try to close CD/DVD drive
  if (Drive^.DriveType = dtOptical) and
     TryMount and (not mbDriveReady(Drv)) then
    begin
       DriveLabel:= mbGetVolumeLabel(Drv, False);
       mbCloseCD(Drv);
       if mbDriveReady(Drv) then
         mbWaitLabelChange(Drv, DriveLabel);
    end
  // Try to connect to mapped network drive
  else if (Drive^.DriveType = dtNetwork) and
     TryMount and (not mbDriveReady(Drv)) then
    begin
      wsLocalName  := CeUtf8ToUtf16(ExtractFileDrive(Drive^.Path));
      wsRemoteName := CeUtf8ToUtf16(Drive^.DriveLabel);
      TNetworkThread.Connect(PWideChar(wsLocalName), PWideChar(wsRemoteName), RESOURCETYPE_DISK);
    end
  // Try to unlock BitLocker Drive
  else if TryMount then begin
    mbDriveUnlock(Drive^.Path);
  end;
  Result:= mbDriveReady(Drv);
end;
{$ELSEIF DEFINED(DARWIN)}
begin
  // Because we show under Mac OS X only mounted volumes
  Result:= True;
end;
{$ELSEIF DEFINED(LINUX)}
var
  mtab: PIOFile;
  pme: PMountEntry;
begin
  Result:= False;
  mtab:= setmntent(_PATH_MOUNTED,'r');
  if not Assigned(mtab) then exit;
  pme:= getmntent(mtab);
  while (pme <> nil) do
  begin
    if CeSysToUtf8(pme.mnt_dir) = Drive^.Path then
    begin
      Result:= True;
      Break;
    end;
    pme:= getmntent(mtab);
  end;
  endmntent(mtab);

  if not Result and TryMount then
    Result := MountDrive(Drive);
end;
{$ELSE}
begin
  Result:= True;
end;
{$ENDIF}

function mbFileNameToSysEnc(const LongPath: String): String;
{$IFDEF MSWINDOWS}
begin
  Result:= CeUtf8ToSys(LongPath);
  if Pos('?', Result) <> 0 then
    mbGetShortPathName(LongPath, Result);
end;
{$ELSE}
begin
  Result:= CeUtf8ToSys(LongPath);
end;
{$ENDIF}

function AccessDenied(LastError: Integer): Boolean;
{$IF DEFINED(MSWINDOWS)}
begin
  Result:= (LastError = ERROR_ACCESS_DENIED);
end;
{$ELSE}
begin
  Result:= (LastError = ESysEPERM) or (LastError = ESysEACCES);
end;
{$ENDIF}

procedure FixFormIcon(Handle: LCLType.HWND);
begin
  // Workaround for Lazarus issue 0018484.
  // Any form that sets its own icon should call this in FormCreate.
{$IFDEF WINDOWS}
  Windows.SetClassLong(Handle, GCL_HICONSM, 0);
  Windows.SetClassLong(Handle, GCL_HICON, 0);
{$ENDIF}
end;

procedure HideConsoleWindow;
begin
{$IFDEF WINDOWS}
  if isConsole then ShowWindow(GetConsoleWindow, SW_HIDE);
{$ENDIF}
end;

procedure FixDateNamesToUTF8;
var
  i: Integer;
begin
  with DefaultFormatSettings do
  begin
    for i := Low(ShortMonthNames) to High(ShortMonthNames) do
      ShortMonthNames[i] := SysToUTF8(ShortMonthNames[i]);
    for i := Low(ShortDayNames) to High(ShortDayNames) do
      ShortDayNames[i] := SysToUTF8(ShortDayNames[i]);
    for i := Low(LongMonthNames) to High(LongMonthNames) do
      LongMonthNames[i] := SysToUTF8(LongMonthNames[i]);
    for i := Low(LongDayNames) to High(LongDayNames) do
      LongDayNames[i] := SysToUTF8(LongDayNames[i]);
  end;
end;

function ParamStrU(Param: Integer): String;
{$IFDEF UNIX}
begin
  Result:= SysToUTF8(ObjPas.ParamStr(Param));
end;
{$ELSE}
begin
  if (Param >= 0) and (Param < argc) then
    Result:= StrPas(argv[Param])
  else
    Result:= EmptyStr;
end;
{$ENDIF}

function ParamStrU(const Param: String): String;
{$IFDEF UNIX}
begin
  Result:= SysToUTF8(Param);
end;
{$ELSE}
begin
  Result:= Param;
end;
{$ENDIF}

{ EInvalidQuoting }

constructor EInvalidQuoting.Create;
begin
  inherited Create(rsMsgInvalidQuoting);
end;

function GetCurrentDirectory(Process: THandle): String;
begin
{$IF DEFINED(MSWINDOWS)}
  Result := GetRemoteProcessCurrentDirectory(Process);
{$ELSEIF DEFINED(DARWIN)}
  Result := GetProcessCurrentDirectory(Process);
{$ELSEIF DEFINED(XDG)}
  Result := fpReadLink('/proc/' + IntToStr(Process) + '/cwd');
{$ELSE}
  Result := EmptyStr;
{$ENDIF}
end;

{ GetCurrentUserName }
function GetCurrentUserName : String;
{$IF DEFINED(MSWINDOWS)}
var
  wsUserName    : UnicodeString;
  dwUserNameLen : DWORD = UNLEN + 1;
begin
  SetLength(wsUserName, dwUserNameLen);
  if GetUserNameW(PWideChar(wsUserName), dwUserNameLen) then
  begin
    SetLength(wsUserName, dwUserNameLen - 1);
    Result := UTF16ToUTF8(wsUserName);
  end
  else
    Result := 'Unknown';
end;
{$ELSEIF DEFINED(UNIX)}
begin
  Result:= SysToUTF8(GetEnvironmentVariable('USER'));
end;
{$ENDIF}

{ GetComputerNetName }
function GetComputerNetName: String;
{$IF DEFINED(MSWINDOWS)}
var
  Size: DWORD = MAX_PATH;
  Buffer: array[0..Pred(MAX_PATH)] of WideChar;
begin
  if GetComputerNameW(Buffer, Size) then
    Result := UTF16ToUTF8(UnicodeString(Buffer))
  else
    Result := ''
end;
{$ELSEIF DEFINED(UNIX)}
begin
  Result:= SysToUTF8(GetHostName);
end;
{$ENDIF}

{$PUSH}
{$WARNINGS OFF}
function NotifyPlatformMarkResources: PtrUInt;
begin
  {$IFDEF DARWIN}
  Result:= PtrUInt(NSAutoreleasePool.new);
  {$ENDIF}
end;
{$POP}

procedure NotifyPlatformCleanupResources(const context: PtrUInt);
begin
  {$IFDEF DARWIN}
  NSAutoreleasePool(context).release;
  {$ENDIF}
end;

function mbFileNameToNative(const FileName: String): NativeString;
{$IF DEFINED(MSWINDOWS) and DEFINED(FPC_HAS_CPSTRING)}
begin
  Result:= UTF16LongName(FileName);
end;
{$ELSE}
begin
  Result:= Utf8ToSys(FileName);
end;
{$ENDIF}

function ReadQuarantine(const FileName: String): String;
{$IF DEFINED(MSWINDOWS)}
var
  Size: Int64;
  Handle: THandle;
begin
  Result:= EmptyStr;
  Handle:= mbFileOpen(FileName + ':Zone.Identifier', fmOpenRead or fmShareDenyNone);
  if (Handle <> feInvalidHandle) then
  begin
    Size:= FileGetSize(Handle);
    if (Size > 0) then
    begin
      SetLength(Result, Size);
      if (FileRead(Handle, Result[1], Size) <> Size) then
      begin
        Result:= EmptyStr
      end;
    end;
    FileClose(Handle);
  end;
end;
{$ELSEIF DEFINED(DARWIN)}
const
  AttrName = 'com.apple.quarantine';
var
  Size: ssize_t = MaxSmallint;
begin
  SetLength(Result, Size);
  Size:= getxattr(PAnsiChar(FileName), PAnsiChar(AttrName), Pointer(Result), Size, 0, 0);
  if (Size > 0) then
    SetLength(Result, Size)
  else begin
    SetLength(Result, 0);
  end;
end;
{$ELSE}
begin
  Result:= EmptyStr;
end;
{$ENDIF}

function WriteQuarantine(const FileName: String; Value: String; Attr: TFileAttrs): Boolean;
{$IF DEFINED(MSWINDOWS)}
const
  ft: TFileTime = ( dwLowDateTime: $FFFFFFFF; dwHighDateTime: $FFFFFFFF; );
var
  Handle: THandle;
  Name: UnicodeString;
begin
  Name:= UTF16LongName(FileName);

  if FileIsReadOnly(Attr) then
  begin
    SetFileAttributesW(PWideChar(Name), FILE_ATTRIBUTE_NORMAL);
  end;
  Handle:= CreateFileW(PWideChar(Name + ':Zone.Identifier'),
                       GENERIC_WRITE or FILE_WRITE_ATTRIBUTES,
                       FILE_SHARE_READ or FILE_SHARE_WRITE or FILE_SHARE_DELETE,
                       nil,
                       OPEN_ALWAYS,
                       FILE_ATTRIBUTE_NORMAL,
                       0);

  Result:= Handle <> INVALID_HANDLE_VALUE;
  if Result then
  begin
    if (GetLastError <> ERROR_ALREADY_EXISTS) then
    begin
      Windows.SetFileTime(Handle, nil, @ft, @ft);
      Result:= FileWrite(Handle, Value[1], Length(Value)) = Length(Value);
    end;
    CloseHandle(Handle);
  end;
  if FileIsReadOnly(Attr) then
  begin
    SetFileAttributesW(PWideChar(Name), Attr);
  end;
end;
{$ELSEIF DEFINED(DARWIN)}
const
  AttrName = 'com.apple.quarantine';
begin
  Result:= setxattr(PAnsiChar(FileName), PAnsiChar(AttrName),
                    PAnsiChar(Value), Length(Value), 0, XATTR_NOFOLLOW or XATTR_CREATE) = 0;
end;
{$ELSE}
begin
  Result:= True;
end;
{$ENDIF}

end.
