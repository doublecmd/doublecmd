{
    Double Commander
    -------------------------------------------------------------------------
    Get system folders.

    Copyright (C) 2006-2022 Alexander Koblov (alexx2000@mail.ru)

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

unit uSysFolders;

{$mode ObjFPC}{$H+}
{$IFDEF DARWIN}
{$modeswitch objectivec2}
{$ENDIF}

interface

uses
  Classes, SysUtils;

type
  TUserFolder = (ufDesktop, ufDocuments, ufDownloads, ufMusic, ufPictures, ufVideos);

function GetUserFolderPath(AFolder: TUserFolder): String;


{en
   Get the user home directory
   @returns(The user home directory)
}
function GetHomeDir : String;
{en
   Get the appropriate directory for the application's configuration files
   @returns(The directory for the application's configuration files)
}
function GetAppConfigDir: String;
{en
   Get the appropriate directory for the application's cache files
   @returns(The directory for the application's cache files)
}
function GetAppCacheDir: String;
{en
   Get the appropriate directory for the application's data files
   @returns(The directory for the application's data files)
}
function GetAppDataDir: String;

implementation

uses
  DCOSUtils, DCStrUtils, DCConvertEncoding, LazUTF8
{$IF DEFINED(MSWINDOWS)}
  , Windows, ShlObj, DCWindows, uShellFolder
{$ENDIF}
{$IF DEFINED(UNIX)}
  , BaseUnix, Unix, DCUnix
  {$IF DEFINED(DARWIN)}
  , CocoaAll, uDarwinFile
  {$ELSEIF DEFINED(HAIKU)}
  , DCHaiku
  {$ELSE}
  , uXdg, uGLib2
  {$ENDIF}
{$ENDIF}
  ;

function GetUserFolderPath(AFolder: TUserFolder): String;
{$IF DEFINED(MSWINDOWS)}
const
  Folders: array[TUserFolder] of Integer = (CSIDL_DESKTOPDIRECTORY, CSIDL_PERSONAL,
    0, CSIDL_MYMUSIC, CSIDL_MYPICTURES, CSIDL_MYVIDEO);
var
  FolderPath: array[0..MAX_PATH] of WideChar;
begin
  Result:= EmptyStr;
  if AFolder = ufDownloads then
  begin
    if Win32MajorVersion > 5 then GetKnownFolderPath(FOLDERID_Downloads, Result);
  end
  else if Succeeded(SHGetFolderPathW(0, Folders[AFolder] or CSIDL_FLAG_DONT_VERIFY,
    0, SHGFP_TYPE_CURRENT, @FolderPath[0])) then
    Result:= UTF16ToUTF8(UnicodeString(FolderPath));
{$ELSEIF DEFINED(DARWIN)}
const
  Folders: array[TUserFolder] of NSSearchPathDirectory = (NSDesktopDirectory,
    NSDocumentDirectory, NSDownloadsDirectory, NSMusicDirectory, NSPicturesDirectory,
    NSMoviesDirectory);
var
  Paths: NSArray;
begin
  Paths:= NSFileManager.defaultManager.URLsForDirectory_inDomains(Folders[AFolder], NSUserDomainMask);
  if Paths.count > 0 then
    Result:= NSURL(Paths.objectAtIndex(0)).path.UTF8String
  else
    Result:= EmptyStr;
{$ELSEIF DEFINED(HAIKU)}
begin
  Result:= EmptyStr;
{$ELSE}
var
  Directory: TGUserDirectory;
begin
  case AFolder of
    ufDesktop: Directory:= G_USER_DIRECTORY_DESKTOP;
    ufDocuments: Directory:= G_USER_DIRECTORY_DOCUMENTS;
    ufDownloads: Directory:= G_USER_DIRECTORY_DOWNLOAD;
    ufMusic: Directory:= G_USER_DIRECTORY_MUSIC;
    ufPictures: Directory:= G_USER_DIRECTORY_PICTURES;
    ufVideos: Directory:= G_USER_DIRECTORY_VIDEOS;
  end;
  Result:= SysToUTF8(g_get_user_special_dir(Directory));
{$ENDIF}
end;

function GetHomeDir : String;
begin
{$IF DEFINED(MSWINDOWS)}
  Result:= ExcludeBackPathDelimiter(mbGetEnvironmentVariable('USERPROFILE'));
{$ELSEIF DEFINED(DARWIN)}
  Result:= NSHomeDirectory.UTF8String;
{$ELSE}
  {$IF DEFINED(HAIKU)}
  if mbFindDirectory(B_USER_DIRECTORY, -1, True, Result) then
    Result:= ExcludeBackPathDelimiter(Result)
  else
  {$ENDIF}
  Result:= ExcludeBackPathDelimiter(SysToUTF8(GetEnvironmentVariable('HOME')));
{$ENDIF}
end;

function GetAppConfigDir: String;
{$IF DEFINED(MSWINDOWS)}
const
  SHGFP_TYPE_CURRENT = 0;
var
  wPath: array[0..MAX_PATH-1] of WideChar;
  wUser: UnicodeString;
  dwLength: DWORD;
begin
  if SUCCEEDED(SHGetFolderPathW(0, CSIDL_APPDATA or CSIDL_FLAG_CREATE, 0, SHGFP_TYPE_CURRENT, @wPath[0])) or
     SUCCEEDED(SHGetFolderPathW(0, CSIDL_LOCAL_APPDATA or CSIDL_FLAG_CREATE, 0, SHGFP_TYPE_CURRENT, @wPath[0])) then
  begin
    Result := UTF16ToUTF8(UnicodeString(wPath));
  end
  else
  begin
    dwLength := UNLEN + 1;
    SetLength(wUser, dwLength);
    if GetUserNameW(PWideChar(wUser), @dwLength) then
    begin
      SetLength(wUser, dwLength - 1);
      Result := GetTempDir + UTF16ToUTF8(wUser);
    end
    else
      Result := EmptyStr;
  end;
  if Result <> '' then
    Result := Result + DirectorySeparator + ApplicationName;
end;
{$ELSEIF DEFINED(DARWIN)}
begin
  Result:= GetHomeDir + '/Library/Preferences/' + ApplicationName;
end;
{$ELSEIF DEFINED(HAIKU)}
begin
  if mbFindDirectory(B_USER_SETTINGS_DIRECTORY, -1, True, Result) then
    Result:= IncludeTrailingBackslash(Result) + ApplicationName
  else begin
    Result:= GetHomeDir + '/config/settings/' + ApplicationName;
  end;
end;
{$ELSE}
var
  uinfo: PPasswordRecord;
begin
  uinfo:= getpwuid(fpGetUID);
  if (uinfo <> nil) and (uinfo^.pw_dir <> '') then
    Result:= CeSysToUtf8(uinfo^.pw_dir) + '/.config/' + ApplicationName
  else
    Result:= ExcludeTrailingPathDelimiter(SysToUTF8(SysUtils.GetAppConfigDir(False)));
end;
{$ENDIF}

function GetAppCacheDir: String;
{$IF DEFINED(MSWINDOWS)}
var
  APath: array[0..MAX_PATH] of WideChar;
begin
  if SHGetSpecialFolderPathW(0, APath, CSIDL_LOCAL_APPDATA, True) then
    Result:= UTF16ToUTF8(UnicodeString(APath)) + DirectorySeparator + ApplicationName
  else
    Result:= GetAppConfigDir;
end;
{$ELSEIF DEFINED(DARWIN)}
begin
  Result:= TDarwinFileUtil.getSpecifiedFolderPath(NSCachesDirectory);
end;
{$ELSEIF DEFINED(HAIKU)}
begin
  if mbFindDirectory(B_USER_CACHE_DIRECTORY, -1, True, Result) then
    Result:= IncludeTrailingBackslash(Result) + ApplicationName
  else begin
    Result:= GetHomeDir + '/config/cache/' + ApplicationName;
  end;
end;
{$ELSE}
var
  uinfo: PPasswordRecord;
begin
  uinfo:= getpwuid(fpGetUID);
  if (uinfo <> nil) and (uinfo^.pw_dir <> '') then
    Result:= CeSysToUtf8(uinfo^.pw_dir) + '/.cache/' + ApplicationName
  else
    Result:= GetHomeDir + '/.cache/' + ApplicationName;
end;
{$ENDIF}

function GetAppDataDir: String;
{$IF DEFINED(MSWINDOWS)}
begin
  Result:= GetAppCacheDir;
end;
{$ELSEIF DEFINED(DARWIN)}
begin
  Result:= TDarwinFileUtil.getSpecifiedFolderPath(NSApplicationSupportDirectory);
end;
{$ELSEIF DEFINED(HAIKU)}
begin
  if mbFindDirectory(B_USER_DATA_DIRECTORY, -1, True, Result) then
    Result:= IncludeTrailingBackslash(Result) + ApplicationName
  else begin
    Result:= GetHomeDir + '/config/data/' + ApplicationName;
  end;
end;
{$ELSE}
begin
  Result:= IncludeTrailingPathDelimiter(GetUserDataDir) + ApplicationName;
end;
{$ENDIF}

end.

