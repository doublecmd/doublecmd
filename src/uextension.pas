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
    FCapsFlags: UInt32;
    FPluginVersion: UIntPtr;
  public
    destructor Destroy; override;
    procedure InitializeExtension(StartupInfo: PExtensionStartupInfo);
    function DoExtensionInitialize(ExtensionInitialize: TExtensionInitializeProc): Boolean;
  end;

implementation

uses
  Math, LazFileUtils, DCOSUtils, fDialogBox, uGlobs, uGlobsPaths, uLog, uDebug,
  uDCVersion, Forms, Controls, LCLType, fMain, uFormCommands;

type
  TExecuteCommandHelper = class
  public
    FParent: TLCLHandle;
    FCommand: String;
    FParams: TStringArray;
    FResult: TCommandFuncResult;
    procedure DoExecuteCommand;
  end;

procedure TExecuteCommandHelper.DoExecuteCommand;
var
  AForm: TCustomForm;
  AControl: TWinControl;
  FormCmds: IFormCommands;
begin
  FResult := cfrNotFound;

  if FParent <> 0 then
  begin
    AControl := FindControl(FParent);
    if Assigned(AControl) then
    begin
      AForm := GetParentForm(AControl);
      if Assigned(AForm) and AForm.GetInterface(IFormCommands, FormCmds) then
      begin
        FResult := FormCmds.ExecuteCommand(FCommand, FParams);
        Exit;
      end;
    end;
  end;

  if Assigned(frmMain) then
    FResult := frmMain.Commands.Commands.ExecuteCommand(FCommand, FParams);
end;

function PluginExecuteCommand(Parent: UIntPtr; Command, Params: PAnsiChar): IntPtr; dcpcall;
var
  sParams: String;
  Helper: TExecuteCommandHelper;
begin
  if (Command = nil) or (Command^ = #0) then
    Exit(Ord(cfrNotFound));

  Helper := TExecuteCommandHelper.Create;
  try
    Helper.FParent := TLCLHandle(Parent);
    Helper.FCommand := StrPas(Command);
    if (Params <> nil) and (Params^ <> #0) then
    begin
      sParams := StrPas(Params);
      Helper.FParams := sParams.Split([#10], TStringSplitOptions.ExcludeEmpty);
    end;

    if GetCurrentThreadId = MainThreadID then
      Helper.DoExecuteCommand
    else
      TThread.Synchronize(nil, @Helper.DoExecuteCommand);

    Result := Ord(Helper.FResult);
  finally
    Helper.Free;
  end;
end;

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
  FCapsFlags:= 0;
  FPluginVersion:= 0;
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
    CreateComponent:= @fDialogBox.CreateComponent;
    if Language.Length < sizeof(LanguageID) then
      LanguageID:= Language;
    DCVersion:= PAnsiChar(uDCVersion.dcVersion);
    DCCommit:= PAnsiChar(uDCVersion.dcRevision);
    DCWidgetSet:= PAnsiChar(uDCVersion.TargetWS);
    LogWrite:= @PluginLogWrite;
    DialogBoxEmbed:= @fDialogBox.DialogBoxEmbed;
    GetDialogFromHandle := @fDialogBox.GetDialogFromHandle;
    ExecuteCommand:= @PluginExecuteCommand;
    DestroyComponent:= @fDialogBox.DestroyComponent;

    // Output fields reported by plugin
    OutPluginVersion:= @FPluginVersion;
    OutFlags:= @FCapsFlags;
  end;
end;

function TDcxModule.DoExtensionInitialize(ExtensionInitialize: TExtensionInitializeProc): Boolean;
var
  StartupInfo: TExtensionStartupInfo;
  ErrorMsg: array [0..Pred(EXT_MAX_PATH)] of AnsiChar;
begin
  Result := True;
  if Assigned(ExtensionInitialize) then
  begin
    InitializeExtension(@StartupInfo);
    ErrorMsg[0]:= #0;
    StartupInfo.OutErrorMsg:= @ErrorMsg;
    ExtensionInitialize(@StartupInfo);
    if (FCapsFlags and EXT_INIT_FAILED) <> 0 then
    begin
      if ErrorMsg[0] <> #0 then
        logWrite(Format('Failed to initialize %s: %s', [ExtractFileName(FModulePath), StrPas(ErrorMsg)]), lmtError, True, True)
      else
        DCDebug(Format('Failed to initialize %s: EXT_INIT_FAILED reported', [ExtractFileName(FModulePath)]));
      Result := False;
    end;
  end;
end;


end.

