{
   Double commander
   -------------------------------------------------------------------------
   Push some useful functions to Lua

   Copyright (C) 2016-2025 Alexander Koblov (alexx2000@mail.ru)

   This library is free software; you can redistribute it and/or
   modify it under the terms of the GNU Lesser General Public
   License as published by the Free Software Foundation; either
   version 2.1 of the License, or (at your option) any later version.

   This library is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
   Lesser General Public License for more details.

   You should have received a copy of the GNU General Public License
   along with this program. If not, see <http://www.gnu.org/licenses/>.
}

unit uLuaPas;

{$mode objfpc}{$H+}

interface

uses
  uDCUtils, Classes, SysUtils, Lua;

procedure RegisterPackages(L : Plua_State);
procedure SetPackagePath(L: Plua_State; const Path: String);
function LuaPCall(L : Plua_State; nargs, nresults : Integer): Boolean;
function ExecuteScript(const FileName: String; Args: array of String; var sErrorToReportIfAny:string): Boolean;

{$IFDEF TURN_OFF_LUA_JIT}
procedure TurnOffLuaJit(L : Plua_State);
{$ENDIF}

implementation

uses
  Forms, Dialogs, Clipbrd, LazUTF8, LConvEncoding, uLng, DCOSUtils,
  DCConvertEncoding, fMain, uFormCommands, uOSUtils, uGlobs, uLog,
  uClipboard, uShowMsg, uLuaStd, uFindEx, uConvEncoding, uFileProcs,
  uFilePanelSelect, uMasks, LazFileUtils, Character, UnicodeData,
  DCBasicTypes, Variants, uFile, uFileProperty, uFileSource,
  uFileSourceProperty, uFileSourceUtil, uFileSystemFileSource,
  uStashFilesBackend, Process,
  uDefaultFilePropertyFormatter, DCDateTimeUtils, uShellExecute;

function luaTableToStringArray(L: Plua_State; index: Integer): TStringArray;
var
  tableLength: Integer;
  i: Integer;
  currentPChar: PChar;
  currentCharLen: size_t;
begin
  Result:= nil;

  if NOT lua_istable(L, index) then
    Exit;
  tableLength:= lua_objlen(L, index);
  if tableLength = 0 then
    Exit;
  SetLength(Result, tableLength);

  for i := 1 to tableLength do begin
    lua_rawgeti(L, index, i);

    currentPChar:= lua_tolstring(L, -1, @currentCharLen);
    if currentPChar <> nil then begin
      SetString(Result[i-1], currentPChar, currentCharLen);
    end else begin
      Result[i-1]:= '';
    end;

    lua_pop(L, 1);
  end;
end;

procedure luaStringArrayToTable(L: Plua_State; const stringArray: TStringArray);
var
  i: Integer;
  arrayLength: Integer;
begin
  arrayLength := Length(stringArray);
  lua_createtable(L, arrayLength, 0);

  if arrayLength = 0 then
    Exit;

  for i := 0 to arrayLength - 1 do begin
    lua_pushlstring(L, PChar(stringArray[i]), Length(stringArray[i]));
    lua_rawseti(L, -2, i + 1);
  end;
end;

procedure luaPushSearchRec(L : Plua_State; Rec: PSearchRecEx);
begin
  lua_pushlightuserdata(L, Rec);
  lua_newtable(L);
  lua_pushinteger(L, Rec^.Time);
  lua_setfield(L, -2, 'Time');
  lua_pushinteger(L, Rec^.Size);
  lua_setfield(L, -2, 'Size');
  lua_pushinteger(L, Rec^.Attr);
  lua_setfield(L, -2, 'Attr');
  lua_pushstring(L, Rec^.Name);
  lua_setfield(L, -2, 'Name');
end;

function luaFindFirst(L : Plua_State) : Integer; cdecl;
var
  Path: String;
  Rec: PSearchRecEx;
begin
  New(Rec);
  Path:= lua_tostring(L, 1);
  if FindFirstEx(Path, fffPortable, Rec^) = 0 then
  begin
    Result:= 2;
    luaPushSearchRec(L, Rec);
  end
  else begin
    FindCloseEx(Rec^);
    lua_pushnil(L);
    Dispose(Rec);
    Result:= 1;
  end;
end;

function luaFindNext(L : Plua_State) : Integer; cdecl;
var
  Rec: PSearchRecEx;
begin
  Rec:= lua_touserdata(L, 1);
  if (Rec <> nil) and (FindNextEx(Rec^) = 0) then
  begin
    Result:= 2;
    luaPushSearchRec(L, Rec);
  end
  else begin
    lua_pushnil(L);
    Result:= 1;
  end;
end;

function luaFindClose(L : Plua_State) : Integer; cdecl;
var
  Rec: PSearchRecEx;
begin
  Rec:= lua_touserdata(L, 1);
  if Assigned(Rec) then
  begin
    FindCloseEx(Rec^);
    Dispose(Rec);
  end;
  Result:= 0;
end;

function luaSleep(L : Plua_State) : Integer; cdecl;
begin
  Result:= 0;
  Sleep(lua_tointeger(L, 1));
end;

function luaGetTickCount(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushinteger(L, GetTickCount64);
end;

function luaFileGetAttr(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushinteger(L, FileGetAttr(mbFileNameToNative(lua_tostring(L, 1))));
end;

function luaFileExists(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushboolean(L, mbFileExists(lua_tostring(L, 1)));
end;

function luaDirectoryExists(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushboolean(L, mbDirectoryExists(lua_tostring(L, 1)));
end;

function luaCreateDirectory(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushboolean(L, mbForceDirectory(lua_tostring(L, 1)));
end;

function luaRemoveDirectory(L : Plua_State) : Integer; cdecl;
var
  sDir: String;
  Res: Boolean = True;
begin
  Result:= 1;
  sDir:= lua_tostring(L, 1);
  if mbDirectoryExists(sDir) then
  begin
    DelTree(sDir);
    if mbDirectoryExists(sDir) then
      Res:= False;
  end;
  lua_pushboolean(L, Res);
end;

function luaCreateHardLink(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushboolean(L, CreateHardLink(lua_tostring(L, 1), lua_tostring(L, 2)));
end;

function luaCreateSymbolicLink(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushboolean(L, CreateSymLink(lua_tostring(L, 1), lua_tostring(L, 2)));
end;

function luaReadSymbolicLink(L : Plua_State) : Integer; cdecl;
var
  Path: String;
  Recursive: Boolean = False;
begin
  Result:= 1;
  Path:= lua_tostring(L, 1);
  if lua_isboolean(L, 2) then begin
    Recursive:= lua_toboolean(L, 2)
  end;
  if Recursive then
    Path:= mbReadAllLinks(Path)
  else begin
    Path:= ReadSymLink(Path);
  end;
  lua_pushstring(L, Path);
end;

function luaExtractFilePath(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushstring(L, ExtractFilePath(lua_tostring(L, 1)));
end;

function luaExtractFileDrive(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushstring(L, ExtractFileDrive(lua_tostring(L, 1)));
end;

function luaExtractFileName(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushstring(L, ExtractFileName(lua_tostring(L, 1)));
end;

function luaExtractFileExt(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushstring(L, ExtractFileExt(lua_tostring(L, 1)));
end;

function luaMatchesMask(L : Plua_State) : Integer; cdecl;
var
  FileName: String;
  FileMask: String;
  AOptions: TMaskOptions;
begin
  Result:= 1;
  FileName:= lua_tostring(L, 1);
  FileMask:= lua_tostring(L, 2);
  if lua_isnumber(L, 3) then
    AOptions:= TMaskOptions(Integer(lua_tointeger(L, 3)))
  else begin
    AOptions:= [];
  end;
  lua_pushboolean(L, MatchesMask(FileName, FileMask, AOptions));
end;

function luaMatchesMaskList(L : Plua_State) : Integer; cdecl;
var
  FileName: String;
  FileMask: String;
  AOptions: TMaskOptions;
  ASeparatorCharset: String;
begin
  Result:= 1;
  FileName:= lua_tostring(L, 1);
  FileMask:= lua_tostring(L, 2);
  if lua_isstring(L, 3) then
    ASeparatorCharset:= lua_tostring(L, 3)
  else begin
    ASeparatorCharset:= ';';
  end;
  if lua_isnumber(L, 4) then
    AOptions:= TMaskOptions(Integer(lua_tointeger(L, 4)))
  else begin
    AOptions:= [];
  end;
  lua_pushboolean(L, MatchesMaskList(FileName, FileMask, ASeparatorCharset, AOptions));
end;

function luaExtractFileDir(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushstring(L, ExtractFileDir(lua_tostring(L, 1)));
end;

function luaGetAbsolutePath(L : Plua_State) : Integer; cdecl;
var
  FileName, BaseDir: String;
begin
  Result:= 1;
  FileName:= lua_tostring(L, 1);
  BaseDir:= lua_tostring(L, 2);
  lua_pushstring(L, CreateAbsolutePath(FileName, BaseDir));
end;

function luaGetRelativePath(L : Plua_State) : Integer; cdecl;
var
  FileName, BaseDir: String;
begin
  Result:= 1;
  FileName:= lua_tostring(L, 1);
  BaseDir:= lua_tostring(L, 2);
  lua_pushstring(L, CreateRelativePath(FileName, BaseDir));
end;

function luaGetTempName(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushstring(L, GetTempName(GetTempFolderDeletableAtTheEnd));
end;

function utf8_next(L: Plua_State): Integer; cdecl;
var
  S: String;
  C: Integer;
  Len: size_t;
  P: PAnsiChar;
  Index: Integer;
begin
  P:= lua_tolstring(L, lua_upvalueindex(1), @Len);
  Index:= lua_tointeger(L, lua_upvalueindex(2));
  if (Index >= Integer(Len)) then Exit(0);

  P:= P + Index;
  C:= UTF8CodepointSize(P);

  // Partial UTF-8 character
  if (Index + C) > Len then Exit(0);

  SetString(S, P, C);

  lua_pushinteger(L, Index + C);
  lua_replace(L, lua_upvalueindex(2));

  lua_pushinteger(L, Index + 1);
  lua_pushstring(L, S);

  Result:= 2;
end;

function luaNext(L : Plua_State) : Integer; cdecl;
begin
  lua_pushvalue(L, 1);
  lua_pushnumber(L, 0);
  lua_pushcclosure(L, @utf8_next, 2);
  Result:= 1;
end;

function luaPos(L : Plua_State) : Integer; cdecl;
var
  Offset: SizeInt = 1;
  Search, Source: String;
begin
  Result:= 1;
  Search:= lua_tostring(L, 1);
  Source:= lua_tostring(L, 2);
  if lua_isnumber(L, 3) then begin
    Offset:= lua_tointeger(L, 3)
  end;
  lua_pushinteger(L, UTF8Pos(Search, Source, Offset));
end;

function luaCopy(L : Plua_State) : Integer; cdecl;
var
  S: String;
  Start, Count: PtrInt;
begin
  Result:= 1;
  S:= lua_tostring(L, 1);
  Start:= lua_tointeger(L, 2);
  Count:= lua_tointeger(L, 3);
  S:= UTF8Copy(S, Start, Count);
  lua_pushstring(L, S);
end;

function luaLength(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushinteger(L, UTF8Length(lua_tostring(L, 1)));
end;

function luaUpperCase(L : Plua_State) : Integer; cdecl;
var
  S: String;
begin
  Result:= 1;
  S:= lua_tostring(L, 1);
  S:= UTF8UpperCase(S);
  lua_pushstring(L, S);
end;

function luaLowerCase(L : Plua_State) : Integer; cdecl;
var
  S: String;
begin
  Result:= 1;
  S:= lua_tostring(L, 1);
  S:= UTF8LowerCase(S);
  lua_pushstring(L, S);
end;

function luaConvertEncoding(L : Plua_State) : Integer; cdecl;
var
  S, FromEnc, ToEnc: String;
begin
  Result:= 1;
  S:= lua_tostring(L, 1);
  FromEnc:= lua_tostring(L, 2);
  ToEnc:= lua_tostring(L, 3);
  lua_pushstring(L, ConvertEncoding(S, FromEnc, ToEnc));
end;

function luaDetectEncoding(L : Plua_State) : Integer; cdecl;
var
  S: String;
begin
  Result:= 1;
  S:= lua_tostring(L, 1);
  lua_pushstring(L, NormalizeEncoding(DetectEncoding(S)));
end;

function char_prepare(L : Plua_State; out Index: Integer): UnicodeString;
var
  Len: size_t;
  P: PAnsiChar;
begin
  P:= lua_tolstring(L, 1, @Len);
  Result:= UTF8ToUTF16(P, Len);
  if lua_isnumber(L, 2) then
    Index:= Integer(lua_tointeger(L, 2))
  else begin
    Index:= 1;
  end;
end;

function luaIsLower(L : Plua_State) : Integer; cdecl;
var
  Index: Integer;
  S: UnicodeString;
begin
  S:= char_prepare(L, Index);
  try
    lua_pushboolean(L, TCharacter.IsLower(S, Index));
    Result:= 1;
  except
    Result:= 0;
  end;
end;

function luaIsUpper(L : Plua_State) : Integer; cdecl;
var
  Index: Integer;
  S: UnicodeString;
begin
  S:= char_prepare(L, Index);
  try
    lua_pushboolean(L, TCharacter.IsUpper(S, Index));
    Result:= 1;
  except
    Result:= 0;
  end;
end;

function luaIsDigit(L : Plua_State) : Integer; cdecl;
var
  Index: Integer;
  S: UnicodeString;
begin
  S:= char_prepare(L, Index);
  try
    lua_pushboolean(L, TCharacter.IsDigit(S, Index));
    Result:= 1;
  except
    Result:= 0;
  end;
end;

function luaIsLetter(L : Plua_State) : Integer; cdecl;
var
  Index: Integer;
  S: UnicodeString;
begin
  S:= char_prepare(L, Index);
  try
    lua_pushboolean(L, TCharacter.IsLetter(S, Index));
    Result:= 1;
  except
    Result:= 0;
  end;
end;

function luaIsLetterOrDigit(L : Plua_State) : Integer; cdecl;
var
  Index: Integer;
  S: UnicodeString;
begin
  S:= char_prepare(L, Index);
  try
    lua_pushboolean(L, TCharacter.IsLetterOrDigit(S, Index));
    Result:= 1;
  except
    Result:= 0;
  end;
end;

function luaGetUnicodeCategory(L : Plua_State) : Integer; cdecl;
var
  Index: Integer;
  S: UnicodeString;
begin
  S:= char_prepare(L, Index);
  try
    lua_pushinteger(L, lua_Integer(TCharacter.GetUnicodeCategory(S, Index)));
    Result:= 1;
  except
    Result:= 0;
  end;
end;

function luaClipbrdClear(L : Plua_State) : Integer; cdecl;
begin
  Result:= 0;
  Clipboard.Clear;
end;

function luaClipbrdGetText(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  lua_pushstring(L, Clipboard.AsText);
end;

function luaClipbrdSetText(L : Plua_State) : Integer; cdecl;
begin
  Result:= 0;
  ClipboardSetText(luaL_checkstring(L, 1));
end;

function luaClipbrdSetHtml(L : Plua_State) : Integer; cdecl;
begin
  Result:= 0;
  Clipboard.SetAsHtml(luaL_checkstring(L, 1));
end;

function luaStashGetAsText(L : Plua_State) : Integer; cdecl;
var
  paths: TStringArray;
  path: String;
  stringBuilder: TAnsiStringBuilder;
begin
  Result:= 1;
  stringBuilder:= TAnsiStringBuilder.Create;
  paths:= stashFilesBackend.toStringArray;
  for path in paths do begin
    stringBuilder.Append( path );
    stringBuilder.Append( #10 );
  end;
  lua_pushstring(L, stringBuilder.ToString);
  stringBuilder.Free;
end;

function luaStashGetAsTable(L : Plua_State) : Integer; cdecl;
begin
  Result:= 1;
  luaStringArrayToTable(L, stashFilesBackend.toStringArray);
end;

function luaStashAddAsText(L : Plua_State) : Integer; cdecl;
var
  paths: TStringArray;
begin
  Result:= 0;
  paths:= lua_tostring(L,1).split( #10 );
  stashFilesBackend.addFromStringArray(paths);
end;

function luaStashAddAsTable(L : Plua_State) : Integer; cdecl;
var
  paths: TStringArray;
begin
  Result:= 0;
  paths:= luaTableToStringArray(L, 1);
  stashFilesBackend.addFromStringArray(paths);
end;

function luaStashSetAsText(L : Plua_State) : Integer; cdecl;
var
  paths: TStringArray;
begin
  Result:= 0;
  paths:= lua_tostring(L,1).split( #10 );
  stashFilesBackend.setFromStringArray( paths );
end;

function luaStashSetAsTable(L : Plua_State) : Integer; cdecl;
var
  paths: TStringArray;
begin
  Result:= 0;
  paths:= luaTableToStringArray(L, 1);
  stashFilesBackend.setFromStringArray(paths);
end;

function luaMessageBox(L : Plua_State) : Integer; cdecl;
var
  flags: Integer;
  text, caption: PAnsiChar;
begin
  Result:= 1;
  text:= luaL_checkstring(L, 1);
  caption:= luaL_checkstring(L, 2);
  flags:= Integer(lua_tointeger(L, 3));
  flags:= ShowMessageBox(text, caption, flags);
  lua_pushinteger(L, flags);
end;

function luaInputQuery(L : Plua_State) : Integer; cdecl;
var
  AValue: String;
  AMaskInput: Boolean;
  APrompt, ACaption: PAnsiChar;
begin
  Result:= 1;
  ACaption:= luaL_checkstring(L, 1);
  APrompt:= luaL_checkstring(L, 2);
  AMaskInput:= lua_toboolean(L, 3);
  AValue:= luaL_checkstring(L, 4);
  AMaskInput:= ShowInputQuery(ACaption, APrompt, AMaskInput, AValue);
  lua_pushboolean(L, AMaskInput);
  if AMaskInput then
  begin
    Result:= 2;
    lua_pushstring(L, AValue);
  end;
end;

function luaInputListBox(L : Plua_State) : Integer; cdecl;
var
  AValue: String = '';
  AIndex, ACount: Integer;
  AStringList: TStringList;
  APrompt, ACaption: PAnsiChar;
begin
  Result:= 1;
  if (lua_gettop(L) < 3) or (not lua_istable(L, 3)) then
  begin
    lua_pushnil(L);
    Exit;
  end;
  ACaption:= lua_tocstring(L, 1);
  APrompt:= lua_tocstring(L, 2);
  ACount:= lua_objlen(L, 3);
  AStringList:= TStringList.Create;
  for AIndex := 1 to ACount do
  begin
    lua_rawgeti(L, 3, AIndex);
    AStringList.Add(luaL_checkstring(L, -1));
    lua_pop(L, 1);
  end;
  if lua_isstring(L, 4) then begin
    AValue:= lua_tostring(L, 4);
  end;
  if ShowInputListBox(ACaption, APrompt, AStringList, AValue, AIndex) then
  begin
    Result:= 2;
    lua_pushstring(L, AValue);
    lua_pushinteger(L, AIndex + 1);
  end
  else begin
    lua_pushnil(L);
  end;
  AStringList.Free;
end;

function luaLogWrite(L : Plua_State) : Integer; cdecl;
var
  sText: String;
  bForce: Boolean = True;
  bLogFile: Boolean = False;
  LogMsgType: TLogMsgType = lmtInfo;
begin
  Result:= 0;
  sText:= lua_tostring(L, 1);
  if lua_isnumber(L, 2) then
    LogMsgType:= TLogMsgType(lua_tointeger(L, 2));
  if lua_isboolean(L, 3) then
    bForce:= lua_toboolean(L, 3);
  if lua_isboolean(L, 4) then
    bLogFile:= lua_toboolean(L, 4);
  logWrite(sText, LogMsgType, bForce, bLogFile);
end;

function luaExecuteCommand(L : Plua_State) : Integer; cdecl;
var
  Index,
  Count: Integer;
  Command: String;
  Args: array of String;
  Res: TCommandFuncResult;
begin
  Result:= 1;
  Res:= cfrNotFound;
  Count:= lua_gettop(L);
  if Count > 0 then
  begin
    // Get command
    Command:= lua_tostring(L, 1);
    // Get parameters
    SetLength(Args, Count - 1);
    for Index:= 2 to Count do
     Args[Index - 2]:= lua_tostring(L, Index);
    // Execute internal command
    Res:= frmMain.Commands.Commands.ExecuteCommand(Command, Args);
    Application.ProcessMessages;
  end;
  lua_pushboolean(L, Res = cfrSuccess);
end;

function luaCurrentPanel(L : Plua_State) : Integer; cdecl;
var
  Count: Integer;
begin
  Result:= 1;
  Count:= lua_gettop(L);
  lua_pushinteger(L, Integer(frmMain.SelectedPanel));
  if (Count > 0) then
    frmMain.SetActiveFrame(TFilePanelSelect(lua_tointeger(L, 1)));
end;

function luaExecute(L: Plua_State): Integer; cdecl;
begin
  Result:= 1;
  lua_pushboolean(L, ExecCmdFork(luaL_optstring(L, 1, nil)));
end;

function luaEscapeStr(L : Plua_State): Integer; cdecl;
begin
  Result:= 1;
  lua_pushstring(L, QuoteStr(lua_tostring(L, 1)));
end;

function luaExpandEnv(L : Plua_State) : Integer; cdecl;
var
  S: String;
  Special: Boolean = False;
begin
  Result:= 1;
  S:= lua_tostring(L, 1);
  if lua_isboolean(L, 2) then
    Special:= lua_toboolean(L, 2);
  if Special then
    lua_pushstring(L, ReplaceEnvVars(S))
  else begin
    lua_pushstring(L, mbExpandEnvironmentStrings(S));
  end;
end;

function luaExpandVar(L : Plua_State) : Integer; cdecl;
var
  S: String;
begin
  Result:= 1;
  S:= lua_tostring(L, 1);
  lua_pushstring(L, ReplaceVarParams(S));
end;

function luaRunCommand(L: Plua_State): Integer; cdecl;
var
  Res: Boolean;
  Args: TStringArray;
  Index, Count: Integer;
  Output, ExeName: String;
begin
  Result:= 1;
  Res:= False;
  Count:= lua_gettop(L);
  if Count > 0 then
  begin
    // Get executable
    ExeName:= lua_tostring(L, 1);
    // Get parameters
    SetLength(Args, Count - 1);
    for Index:= 2 to Count do
    begin
      Args[Index - 2]:= lua_tostring(L, Index);
    end;
    // Execute command
    Res:= RunCommand(ExeName, Args, Output);
  end;
  lua_pushboolean(L, Res);
  if Res then
  begin
    Result:= 2;
    lua_pushstring(L, Output);
  end;
end;

function luaFileSetTime(L : Plua_State) : Integer; cdecl;
var
  sFile: String;
  ModificationTime, CreationTime, LastAccessTime: DCBasicTypes.TFileTime;
begin
  Result:= 1;
  sFile:= lua_tostring(L, 1);

  ModificationTime:= UnixFileTimeToFileTime(lua_tointeger(L, 2));
  CreationTime:= UnixFileTimeToFileTime(lua_tointeger(L, 3));
  LastAccessTime:= UnixFileTimeToFileTime(lua_tointeger(L, 4));

  lua_pushboolean(L, mbFileSetTime(sFile, ModificationTime, CreationTime, LastAccessTime));
end;

function luaGetFileProperty(L : Plua_State) : Integer; cdecl;
var
  AFile: TFile;
  AFileSource: IFileSource;
  AValue: Variant;
  FilePropertiesNeeded: TFilePropertiesTypes;
  AIndex: Integer;
const
  FileFuncToProp: array [0..9] of TFilePropertiesTypes = ([fpSize], [fpAttributes], [fpOwner], [fpOwner],
      [fpModificationTime], [fpCreationTime], [fpLastAccessTime], [fpChangeTime], [fpType], [fpComment]);
begin
  Result:= 1;
  if lua_isnumber(L, 2) then
  begin
    AIndex:= lua_tointeger(L, 2);
    if AIndex < 10 then
    begin
      try
        AFile := TFileSystemFileSource.CreateFileFromFile(lua_tostring(L, 1));
      except
        lua_pushnil(L);
        Exit;
      end;
      AFileSource := TFileSystemFileSource.GetFileSource;
      // Retrieve additional properties if needed
      FilePropertiesNeeded:= FileFuncToProp[AIndex];
      if AFileSource.CanRetrieveProperties(AFile, FilePropertiesNeeded) then
        AFileSource.RetrieveProperties(AFile, FilePropertiesNeeded, []);
      case AIndex of
        0: // fsfSize
          begin
            if fpSize in AFile.SupportedProperties then
            begin
              if AFile.SizeProperty.IsValid then
                AValue := AFile.Size;
            end;
          end;
        1: // fsfAttr
          if fpAttributes in AFile.SupportedProperties then
            AValue := AFile.Properties[fpAttributes].Format(DefaultFilePropertyFormatter);
        2: // fsfGroup
          if fpOwner in AFile.SupportedProperties then
            AValue := AFile.OwnerProperty.GroupStr;
        3: // fsfOwner
          if fpOwner in AFile.SupportedProperties then
            AValue := AFile.OwnerProperty.OwnerStr;
        4: // fsfModificationTime
          if fpModificationTime in AFile.SupportedProperties then
          begin
            if AFile.ModificationTimeProperty.IsValid then
              AValue := DateTimeToUnixFileTime(AFile.ModificationTime);
          end;
        5: // fsfCreationTime
          if fpCreationTime in AFile.SupportedProperties then
            AValue := DateTimeToUnixFileTime(AFile.CreationTime);
        6: // fsfLastAccessTime
          if fpLastAccessTime in AFile.SupportedProperties then
            AValue := DateTimeToUnixFileTime(AFile.LastAccessTime);
        7: // fsfChangeTime
          if fpChangeTime in AFile.SupportedProperties then
            AValue := DateTimeToUnixFileTime(AFile.ChangeTime);
        8: // fsfType
          if fpType in AFile.SupportedProperties then
            AValue := AFile.TypeProperty.Format(DefaultFilePropertyFormatter);
        9: // fsfComment:
          if fpComment in AFile.SupportedProperties then
            AValue := AFile.CommentProperty.Format(DefaultFilePropertyFormatter);
      end;
      FreeAndNil(AFile);
    end;
  end;
  case VarType(AValue) of
    varInteger,
    varInt64:
      lua_pushinteger(L, Int64(AValue));
    varString:
      lua_pushstring(L, AValue);
  else
    lua_pushnil(L);
  end;
end;

function luaGetPluginField(L : Plua_State) : Integer; cdecl;
var
  AFile: TFile;
  AFileSource: IFileSource;
  AValue: Variant;
  AName: String;
  FieldIndex, UnitIndex: Integer;
begin
  Result:= 1;
  try
    AFile := TFileSystemFileSource.CreateFileFromFile(lua_tostring(L, 1));
  except
    lua_pushnil(L);
    Exit;
  end;
  AName := upcase(lua_tostring(L, 2));
  FieldIndex := lua_tointeger(L, 3);
  UnitIndex := lua_tointeger(L, 4);
  AFileSource := TFileSystemFileSource.GetFileSource;
  if fspDirectAccess in AFileSource.Properties then
  begin
    if not gWdxPlugins.IsLoaded(AName) then
    begin
      if not gWdxPlugins.LoadModule(AName) then
      begin
        lua_pushnil(L);
        FreeAndNil(AFile);
        Exit;
      end;
    end;
    if gWdxPlugins.GetWdxModule(AName).FileParamVSDetectStr(AFile) then
    begin
      AValue := gWdxPlugins.GetWdxModule(AName).CallContentGetValueV(
        AFile.FullPath, FieldIndex, UnitIndex, 0);
    end;
  end;
  FreeAndNil(AFile);
  case VarType(AValue) of
    varBoolean:
      lua_pushboolean(L, AValue);
    varInteger,
    varInt64:
      lua_pushinteger(L, Int64(AValue));
    varDouble:
      lua_pushnumber(L, Double(AValue));
    varDate:
      lua_pushinteger(L, DateTimeToUnixFileTime(AValue));
    varString:
      lua_pushstring(L, AValue);
  else
    lua_pushnil(L);
  end;
end;

function luaGoToFile(L : Plua_State) : Integer; cdecl;
var
  sFilePath: String;
  bActive: Boolean = True;
begin
  Result:= 0;
  sFilePath:= lua_tostring(L, 1);
  if lua_isboolean(L, 2) then
    bActive:= lua_toboolean(L, 2);
  if bActive then
  begin
    SetFileSystemPath(frmMain.ActiveFrame, ExtractFilePath(sFilePath));
    frmMain.ActiveFrame.SetActiveFilename(ExtractFileName(sFilePath));
  end
  else begin
    SetFileSystemPath(frmMain.NotActiveFrame, ExtractFilePath(sFilePath));
    frmMain.NotActiveFrame.SetActiveFilename(ExtractFileName(sFilePath));
  end;
end;

procedure luaP_register(L : Plua_State; n : PChar; f : lua_CFunction);
begin
  lua_pushcfunction(L, f);
  lua_setfield(L, -2, n);
end;

procedure luaC_register(L : Plua_State; n : PChar; c : PChar);
begin
  lua_pushstring(L, c);
  lua_setfield(L, -2, n);
end;

procedure RegisterPackages(L: Plua_State);
begin
  lua_newtable(L);
    luaP_register(L, 'Sleep', @luaSleep);
    luaP_register(L, 'FindNext', @luaFindNext);
    luaP_register(L, 'FindFirst', @luaFindFirst);
    luaP_register(L, 'FindClose', @luaFindClose);
    luaP_register(L, 'FileExists', @luaFileExists);
    luaP_register(L, 'FileGetAttr', @luaFileGetAttr);
    luaP_register(L, 'GetTickCount', @luaGetTickCount);
    luaP_register(L, 'DirectoryExists', @luaDirectoryExists);
    luaP_register(L, 'CreateDirectory', @luaCreateDirectory);
    luaP_register(L, 'RemoveDirectory', @luaRemoveDirectory);

    luaP_register(L, 'CreateHardLink', @luaCreateHardLink);
    luaP_register(L, 'CreateSymbolicLink', @luaCreateSymbolicLink);
    luaP_register(L, 'ReadSymbolicLink', @luaReadSymbolicLink);

    luaP_register(L, 'ExtractFileExt', @luaExtractFileExt);
    luaP_register(L, 'ExtractFileDir', @luaExtractFileDir);
    luaP_register(L, 'ExtractFilePath', @luaExtractFilePath);
    luaP_register(L, 'ExtractFileName', @luaExtractFileName);
    luaP_register(L, 'ExtractFileDrive', @luaExtractFileDrive);

    luaP_register(L, 'GetAbsolutePath', @luaGetAbsolutePath);
    luaP_register(L, 'GetRelativePath', @luaGetRelativePath);

    luaP_register(L, 'MatchesMask', @luaMatchesMask);
    luaP_register(L, 'MatchesMaskList', @luaMatchesMaskList);

    luaP_register(L, 'Execute', @luaExecute);
    luaP_register(L, 'EscapeStr', @luaEscapeStr);
    luaP_register(L, 'ExpandEnv', @luaExpandEnv);
    luaP_register(L, 'RunCommand', @luaRunCommand);
    luaP_register(L, 'FileSetTime', @luaFileSetTime);
    luaP_register(L, 'GetFileProperty', @luaGetFileProperty);
    luaP_register(L, 'GetTempName', @luaGetTempName);

    luaC_register(L, 'PathDelim', PathDelim);
  lua_setglobal(L, 'SysUtils');

  lua_newtable(L);
    luaP_register(L, 'Pos', @luaPos);
    luaP_register(L, 'Next', @luaNext);
    luaP_register(L, 'Copy', @luaCopy);
    luaP_register(L, 'Length', @luaLength);
    luaP_register(L, 'UpperCase', @luaUpperCase);
    luaP_register(L, 'LowerCase', @luaLowerCase);
    luaP_register(L, 'ConvertEncoding', @luaConvertEncoding);
    luaP_register(L, 'DetectEncoding', @luaDetectEncoding);
  lua_setglobal(L, 'LazUtf8');

  lua_newtable(L);
    luaP_register(L, 'IsLower', @luaIsLower);
    luaP_register(L, 'IsUpper', @luaIsUpper);
    luaP_register(L, 'IsDigit', @luaIsDigit);
    luaP_register(L, 'IsLetter', @luaIsLetter);
    luaP_register(L, 'IsLetterOrDigit', @luaIsLetterOrDigit);
    luaP_register(L, 'GetUnicodeCategory', @luaGetUnicodeCategory);
  lua_setglobal(L, 'Char');

  lua_newtable(L);
    luaP_register(L, 'Clear', @luaClipbrdClear);
    luaP_register(L, 'GetAsText', @luaClipbrdGetText);
    luaP_register(L, 'SetAsText', @luaClipbrdSetText);
    luaP_register(L, 'SetAsHtml', @luaClipbrdSetHtml);
  lua_setglobal(L, 'Clipbrd');

  lua_newtable(L);
    luaP_register(L, 'GetAsText', @luaStashGetAsText);
    luaP_register(L, 'GetAsTable', @luaStashGetAsTable);
    luaP_register(L, 'AddAsText', @luaStashAddAsText);
    luaP_register(L, 'SetAsText', @luaStashSetAsText);
    luaP_register(L, 'AddAsTable', @luaStashAddAsTable);
    luaP_register(L, 'SetAsTable', @luaStashSetAsTable);
  lua_setglobal(L, 'Stash');

  lua_newtable(L);
    luaP_register(L, 'MessageBox', @luaMessageBox);
    luaP_register(L, 'InputQuery', @luaInputQuery);
    luaP_register(L, 'InputListBox', @luaInputListBox);
  lua_setglobal(L, 'Dialogs');

  lua_newtable(L);
    luaP_register(L, 'LogWrite', @luaLogWrite);
    luaP_register(L, 'CurrentPanel', @luaCurrentPanel);
    luaP_register(L, 'ExecuteCommand', @luaExecuteCommand);
    luaP_register(L, 'ExpandVar', @luaExpandVar);
    luaP_register(L, 'GetPluginField', @luaGetPluginField);
    luaP_register(L, 'GoToFile', @luaGoToFile);
  lua_setglobal(L, 'DC');

  ReplaceLibrary(L);
end;

procedure SetPackagePath(L: Plua_State; const Path: String);
var
  APath: String;
begin
  lua_getglobal(L, 'package');
    // Set package.path
    lua_getfield(L, -1, 'path');
      APath := lua_tostring(L, -1);
      APath := StringReplace(APath, '.' + PathDelim, Path, []);
    lua_pop(L, 1);
    lua_pushstring(L, APath);
    lua_setfield(L, -2, 'path');
    // Set package.cpath
    lua_getfield(L, -1, 'cpath');
      APath := lua_tostring(L, -1);
      APath := StringReplace(APath, '.' + PathDelim, Path, []);
    lua_pop(L, 1);
    lua_pushstring(L, APath);
    lua_setfield(L, -2, 'cpath');
  lua_pop(L, 1);
end;

function LuaPCall(L: Plua_State; nargs, nresults: Integer): Boolean;
var
  Status: Integer;
begin
  Status:= lua_pcall(L, nargs, nresults, 0);
  // Check execution result
  if Status <> 0 then begin
    logWrite(lua_tostring(L, -1), lmtError, True, False);
  end;
  Result:= (Status = 0);
end;

function ExecuteScript(const FileName: String; Args: array of String; var sErrorToReportIfAny:string): Boolean;
var
  L: Plua_State;
  Index: Integer;
  Count: Integer;
  Script: String;
  Status: Integer;
begin
  Result:= False;
  sErrorToReportIfAny := '';

  // Load Lua library
  if not IsLuaLibLoaded then
  begin
    if not LoadLuaLib(mbExpandFileName(gLuaLib)) then
    begin
      sErrorToReportIfAny := Format(rsMsgScriptCantFindLibrary, [gLuaLib]);
      Exit;
    end;
  end;

  // Get script file name
  Script:= mbFileNameToSysEnc(FileName);

  L := lua_open;
  if Assigned(L) then
  begin
    luaL_openlibs(L);
    RegisterPackages(L);
    SetPackagePath(L, ExtractFilePath(Script));

    // Load script from file
    Status := luaL_loadfile(L, PAnsiChar(Script));
    if (Status = 0) then
    begin
      // Push arguments
      Count:= Length(Args);
      if (Count > 0) then
      begin
        for Index := 0 to Count - 1 do begin
          lua_pushstring(L, Args[Index]);
        end;
      end;
      // Execute script
      Status := lua_pcall(L, Count, 0, 0)
    end;

    // Check execution result
    if Status <> 0 then begin
      Script:= lua_tostring(L, -1);
      MessageDlg(CeRawToUtf8(Script), mtError, [mbOK], 0);
    end;

    lua_close(L);

    Result:= (Status = 0);
  end;
end;

{$IFDEF TURN_OFF_LUA_JIT}
procedure TurnOffLuaJit(L : Plua_State);
begin
  if NOT luaJIT then
    Exit;
  luaJIT_setmode(L, 0, LUAJIT_MODE_ENGINE or LUAJIT_MODE_OFF);
end;
{$ENDIF}

end.

