{
   Double Commander
   -------------------------------------------------------------------------
   Extension API implementation

   Copyright (C) 2008-2023 Alexander Koblov (alexx2000@mail.ru)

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

unit uExtension;

{$mode objfpc}{$H+}
{$include calling.inc}

interface

uses
  Classes, SysUtils, Extension, Translations;

type

  { TDcxModule }

  TDcxModule = class
  protected
    FPOFile: TPOFile;
    FModulePath: String;
    FModuleHandle: TLibHandle;
  public
    destructor Destroy; override;
    procedure InitializeExtension(StartupInfo: PExtensionStartupInfo);
    function DoExtensionInitialize(ExtensionInitialize: TExtensionInitializeProc): Boolean;
  end;

implementation

uses
  Math, LazFileUtils, DCOSUtils, fDialogBox, uGlobs, uGlobsPaths, uLog, uDebug,
  InterfaceBase, LCLPlatformDef;

function Translate(Translation: Pointer; Identifier, Original: PAnsiChar; Output: PAnsiChar; OutLen: Integer): Integer; dcpcall;
var
  AText: String;
  POFile: TPOFile absolute Translation;
begin
  if (POFile = nil) then
  begin
    Result:= 0;
    Output^:= #0;
  end
  else begin
    AText:= POFile.Translate(Identifier, Original);
    StrPLCopy(Output, AText, OutLen - 1);
    Result:= Min(Length(AText), OutLen - 1);
  end;
end;

procedure PluginLogWrite(Text: PAnsiChar; LogMsgType: Integer; Force: LongBool; LogFile: LongBool); dcpcall;
var
  AMsgType: TLogMsgType;
begin
  if (Text = nil) or (Text^ = #0) then
    Exit;

  if (LogMsgType >= Ord(Low(TLogMsgType))) and (LogMsgType <= Ord(High(TLogMsgType))) then
    AMsgType := TLogMsgType(LogMsgType)
  else
    AMsgType := lmtInfo;

  logWrite(StrPas(Text), AMsgType, Force, LogFile);
end;


{ TDcxModule }

destructor TDcxModule.Destroy;
begin
  inherited Destroy;
  FPOFile.Free;
end;

procedure TDcxModule.InitializeExtension(StartupInfo: PExtensionStartupInfo);
const
  VERSION_API = 6;
var
  Language: String;
  AFileName, APath: String;
begin
  FillByte(StartupInfo^, SizeOf(TExtensionStartupInfo), 0);

  AFileName:= FModulePath;
  APath:= ExtractFilePath(AFileName) + 'language' + PathDelim;
  Language:= ExtractFileExt(ExtractFileNameOnly(gPOFileName));
  AFileName:= APath + ExtractFileNameOnly(AFileName) + Language + '.po';
  if mbFileExists(AFileName) then FPOFile:= TPOFile.Create(AFileName);

  with StartupInfo^ do
  begin
    StructSize:= SizeOf(TExtensionStartupInfo);
    PluginDir:= ExtractFilePath(FModulePath);
    PluginConfDir:= gpCfgDir;
    InputBox:= @fDialogBox.InputBox;
    MessageBox:= @fDialogBox.MessageBox;
    DialogBoxLFM:= @fDialogBox.DialogBoxLFM;
    DialogBoxLRS:= @fDialogBox.DialogBoxLRS;
    DialogBoxLFMFile:= @fDialogBox.DialogBoxLFMFile;
    SendDlgMsg:= @fDialogBox.SendDlgMsg;
    Translation:= FPOFile;
    TranslateString:= @Translate;
    VersionAPI:= VERSION_API;
    MsgChoiceBox:= @fDialogBox.MsgChoiceBox;
    DialogBoxParam:= @fDialogBox.DialogBoxParam;
    SetProperty:= @fDialogBox.SetProperty;
    GetProperty:= @fDialogBox.GetProperty;
    if Language.Length < sizeof(LanguageID) then
      LanguageID:= Language;
    CreateComponent:= @fDialogBox.CreateComponent;
    LogWrite := @PluginLogWrite;
    StrPLCopy(WidgetSet, LCLPlatformDisplayNames[InterfaceBase.WidgetSet.LCLPlatform], High(WidgetSet));

  end;
end;

function TDcxModule.DoExtensionInitialize(ExtensionInitialize: TExtensionInitializeProc): Boolean;
var
  StartupInfo: TExtensionStartupInfo;
begin
  Result := True;
  if Assigned(ExtensionInitialize) then
  begin
    InitializeExtension(@StartupInfo);
    ExtensionInitialize(@StartupInfo);
    if (StartupInfo.OutFlags and EXT_INIT_FAILED) <> 0 then
    begin
      if StartupInfo.OutErrorMsg[0] <> #0 then
        logWrite(Format('Failed to initialize %s: %s', [ExtractFileName(FModulePath), StrPas(StartupInfo.OutErrorMsg)]), lmtError, True, True)
      else
        DCDebug(Format('Failed to initialize %s: reported EXT_INIT_FAILED w/o OutErrorMsg', [ExtractFileName(FModulePath)]));
      Result := False;
    end;
  end;
end;


end.

