{
    Double Commander
    -------------------------------------------------------------------------
    This unit contains realization of Dialog API functions.

    Copyright (C) 2008-2024 Alexander Koblov (alexx2000@mail.ru)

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

unit fDialogBox;

{$mode objfpc}{$H+}
{$include calling.inc}

interface

uses
  Classes, SysUtils, LResources, Forms, Controls, Graphics, Dialogs, StdCtrls,
  Types, Buttons, ExtCtrls, EditBtn, Extension, ComCtrls, DividerBevel, SynEdit,
  RttiUtils, TypInfo, Menus, SpinEx, GraphType, IntfGraphics, FPImage,
  PropertyStorage, JSONPropStorage, LCLType;


type

  { TDialogBox }

  TDialogBox = class(TForm)
    // Dialog events
    procedure DialogBoxShow(Sender: TObject);
    procedure DialogBoxClose(Sender: TObject; var CloseAction: TCloseAction);
    // Universal events
    procedure ControlClick(Sender: TObject);
    procedure ControlDblClick(Sender: TObject);
    procedure ControlEnter(Sender: TObject);
    procedure ControlExit(Sender: TObject);
    procedure {%H-}ControlKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure {%H-}ControlKeyUp(Sender: TObject; var Key: Word; Shift: TShiftState);
    procedure ControlResize(Sender: TObject);
    // Control-specific
    procedure ComboBoxClick(Sender: TObject);
    procedure ComboBoxDblClick(Sender: TObject);
    procedure ComboBoxChange(Sender: TObject);
    procedure EditChange(Sender: TObject);
    procedure EditAcceptPath(Sender: TObject; var Value: String);
    procedure ListBoxClick(Sender: TObject);
    procedure ListBoxDblClick(Sender: TObject);
    procedure ListBoxSelectionChange(Sender: TObject; User: boolean);
    procedure CheckBoxChange(Sender: TObject);
    procedure SpinEditChange(Sender: TObject);
    procedure TimerTimer(Sender: TObject);
  private
    FRect: TRect;
    FText: String;
    FSelf: UIntPtr;
    FLRSData: String;
    FResult: LongBool;
    FDlgProc: TDlgProc;
    FPropValue: String;
    FFloating: Boolean;
    FModuleName: String;
    FInfoList: TStringList;
    FPropsStorage: TPropsStorage;
    FTranslator: TAbstractTranslator;
  private
    function GetComponent(const AName: PAnsiChar): TComponent;
    procedure WritePropValue(const ASection, Item, Value: String);
    function ReadPropValue(const ASection, Item, Default: String): String;
    function FindPropInfo(var AObject: TObject; const AName: String): PPropInfo;
    function SetProperty(AComponent: TComponent; const AName: String; AValue: Pointer; AType: Integer): Boolean;
    function GetProperty(AComponent: TComponent; const AName: String; AValue: Pointer; AType, ASize: Integer): Boolean;
    function ResolveMethodAddress(const AMethodName: String): CodePointer;
    procedure FindDlgMethod(Reader: TReader; const AMethodName: string; var Address: CodePointer; var Error: Boolean);
  protected
    procedure Loaded; override;
    procedure ProcessResource; override;
    function InitResourceComponent(Instance: TComponent; RootAncestor: TClass): Boolean;
  public
    constructor Create(const LRSData: String; DlgProc: TDlgProc; const AModuleName: String = ''; AFloating: Boolean = False); reintroduce;
    destructor Destroy; override;
  end; 

  { TDialogBoxData }

  TDialogBoxData = class
  private
    FLRSData: String;
    FDlgProc: TDlgProc;
    FUserData: Pointer;
    FParentHandle: TLCLHandle;
    FDialogHandle: UIntPtr;
    FFlags: UInt32;
    DialogResult: LongBool;
    procedure ShowDialogBox;
  public
    constructor Create(const LRSData: String; DlgProc: TDlgProc; UserData: Pointer; Flags: UInt32 = 0);
  end;

function InputBox(Caption, Prompt: PAnsiChar; MaskInput: LongBool; Value: PAnsiChar; ValueMaxLen: Integer): LongBool; dcpcall;
function MessageBox(Text, Caption: PAnsiChar; Flags: Longint): Integer; dcpcall;
function MsgChoiceBox(Text, Caption: PAnsiChar; Buttons: PPAnsiChar; BtnDef, BtnEsc: Integer): Integer; dcpcall;
function DialogBoxLFM(LFMData: Pointer; DataSize: LongWord; DlgProc: TDlgProc): LongBool; dcpcall;
function DialogBoxLRS(LRSData: Pointer; DataSize: LongWord; DlgProc: TDlgProc): LongBool; dcpcall;
function DialogBoxLFMFile(lfmFileName: PAnsiChar; DlgProc: TDlgProc): LongBool; dcpcall;
function DialogBoxParam(Data: Pointer; DataSize: LongWord; DlgProc: TDlgProc; Flags: UInt32; UserData, Reserved: Pointer): UIntPtr; dcpcall;
function SendDlgMsg(pDlg: PtrUInt; DlgItemName: PAnsiChar; Msg, wParam, lParam: PtrInt): PtrInt; dcpcall;
function SetProperty(pDlg: UIntPtr; DlgItemName, PropName: PAnsiChar; PropValue: Pointer; PropType: Integer): PtrInt; dcpcall;
function GetProperty(pDlg: UIntPtr; DlgItemName, PropName: PAnsiChar; PropValue: Pointer; PropType, PropSize: Integer): PtrInt; dcpcall;
function CreateComponent(pDlg: UIntPtr; Parent, DlgItemName, DlgItemClass: PAnsiChar; Reserved: Pointer): UIntPtr; dcpcall;
function DestroyComponent(pDlg: UIntPtr; DlgItemName: PAnsiChar): PtrInt; dcpcall;
function DialogBoxEmbed(Parent: UIntPtr; Data: Pointer; DataSize: LongWord; DlgProc: TDlgProc; Flags: UInt32; UserData: Pointer): UIntPtr; dcpcall;
function GetDialogFromHandle(AHandle: UIntPtr): UIntPtr; dcpcall;


implementation

uses
  LCLStrConsts, LazFileUtils, DCOSUtils, DCStrUtils, uShowMsg,
  uDebug, uTranslator, uGlobs, uFileProcs, LCLIntf, uPixMapManager,
  uGlobsPaths, SynEditHighlighter, dmHigh;

const
  JSON_SUFFIX = '_session.json';

type
  TControlProtected = class(TControl);


function InputBox(Caption, Prompt: PAnsiChar; MaskInput: LongBool; Value: PAnsiChar; ValueMaxLen: Integer): LongBool; dcpcall;
var
  sValue: String;
begin
  sValue:= StrPas(Value);
  Result:= ShowInputQuery(Caption, Prompt, MaskInput, sValue);
  if Result then StrLCopy(Value, PAnsiChar(sValue), ValueMaxLen);
end;

function MessageBox(Text, Caption: PAnsiChar; Flags: Longint): Integer; dcpcall;
begin
  Result:= ShowMessageBox(Text, Caption, Flags);
end;

function MsgChoiceBox(Text, Caption: PAnsiChar; Buttons: PPAnsiChar; BtnDef, BtnEsc: Integer): Integer; dcpcall;
var
  AButtons: TStringArray;
begin
  AButtons:= Default(TStringArray);
  while (Buttons^ <> nil) do
  begin
    AddString(AButtons, Buttons^);
    Inc(Buttons);
  end;
  Result:= uShowMsg.MsgChoiceBox(nil, Text, Caption, AButtons, BtnDef, BtnEsc);
end;

function LFMToLRS(const LFMData: String): String;
var
  LFMStream: TStringStream = nil;
  LRSStream: TStringStream = nil;
begin
  try
    LRSStream:= TStringStream.Create('');
    LFMStream:= TStringStream.Create(LFMData);
    LRSObjectTextToBinary(LFMStream, LRSStream);
    Result:= LRSStream.DataString;
  finally
    FreeAndNil(LFMStream);
    FreeAndNil(LRSStream);
  end;
end;

function DialogBox(const LRSData: String; DlgProc: TDlgProc; UserData: Pointer; Flags: UInt32 = 0): LongBool;
var
  AData: TDialogBoxData;
begin
  AData:= TDialogBoxData.Create(LRSData, DlgProc, UserData, Flags);
  try
    if GetCurrentThreadId = MainThreadID then
      AData.ShowDialogBox
    else
      TThread.Synchronize(nil, @AData.ShowDialogBox);
    Result:= AData.DialogResult;
  finally
    AData.Free;
  end;
end;

function DialogBoxLFM(LFMData: Pointer; DataSize: LongWord; DlgProc: TDlgProc): LongBool; dcpcall;
var
  DataString: String;
begin
  if Assigned(LFMData) and (DataSize > 0) then
  begin
    SetString(DataString, LFMData, DataSize);
    Result := DialogBox(LFMToLRS(DataString), DlgProc, nil);
  end
  else
    Result := False;
end;

function DialogBoxLRS(LRSData: Pointer; DataSize: LongWord; DlgProc: TDlgProc): LongBool; dcpcall;
var
  DataString: String;
begin
  if Assigned(LRSData) and (DataSize > 0) then
  begin
    SetString(DataString, LRSData, DataSize);
    Result := DialogBox(DataString, DlgProc, nil);
  end
  else
    Result := False;
end;

function DialogBoxLFMFile(lfmFileName: PAnsiChar; DlgProc: TDlgProc): LongBool; dcpcall;
var
  DataString: String;
begin
  if (lfmFileName = nil) or not mbFileExists(lfmFileName) then
    Result := False
  else begin
    DataString := mbReadFileToString(lfmFileName);
    Result := DialogBox(LFMToLRS(DataString), DlgProc, nil);
  end;
end;

function DialogBoxParam(Data: Pointer; DataSize: LongWord;
  DlgProc: TDlgProc; Flags: UInt32; UserData, Reserved: Pointer): UIntPtr; dcpcall;
var
  DataString: String;
begin
  if (Data = nil) then Exit(0);
  if (DataSize = 0) then Exit(0);
  SetString(DataString, Data, DataSize);

  if (Flags and DB_FILENAME <> 0) then
  begin
    if not mbFileExists(DataString) then Exit(0);
    DataString:= LFMToLRS(mbReadFileToString(DataString));
  end
  else if (Flags and DB_LRS = 0) then
  begin
    DataString:= LFMToLRS(DataString);
  end;

  Result:= UIntPtr(DialogBox(DataString, DlgProc, UserData, Flags));
end;

function DialogBoxEmbed(Parent: UIntPtr; Data: Pointer; DataSize: LongWord; DlgProc: TDlgProc; Flags: UInt32; UserData: Pointer): UIntPtr; dcpcall;
var
  DataString: String;
  DialogBoxData: TDialogBoxData;
begin
  if (Parent = 0) or (Data = nil) or (DataSize = 0) then Exit(0);
  SetString(DataString, Data, DataSize);

  if (Flags and DB_FILENAME <> 0) then
  begin
    if not mbFileExists(DataString) then Exit(0);
    DataString := LFMToLRS(mbReadFileToString(DataString))
  end
  else if (Flags and DB_LRS = 0) then
    DataString := LFMToLRS(DataString);

  DialogBoxData := TDialogBoxData.Create(DataString, DlgProc, UserData, Flags);
  try
    DialogBoxData.FParentHandle := TLCLHandle(Parent);
    if GetCurrentThreadId = MainThreadID then
      DialogBoxData.ShowDialogBox
    else
      TThread.Synchronize(nil, @DialogBoxData.ShowDialogBox);
    Result := DialogBoxData.FDialogHandle;
  finally
    DialogBoxData.Free;
  end;
end;

function GetDialogFromHandle(AHandle: UIntPtr): UIntPtr; dcpcall;
var
  AControl: TWinControl;
begin
  if AHandle = 0 then
    Exit(0);
  AControl := FindControl(TLCLHandle(AHandle));
  if AControl is TDialogBox then
    Result := UIntPtr(AControl)
  else
    Result := 0;
end;

procedure LoadRawPixelsToPicture(AData: PByte; AWidth, AHeight: Integer; AIsBGRA: Boolean; APicture: TPicture);
var
  X, Y: Integer;
  Src, Dst: PByte;
  Desc: TRawImageDescription;
  IntfImg: TLazIntfImage;
  RawImg: TRawImage;
  Col: TFPColor;
begin
  APicture.Bitmap.BeginUpdate;
  try
    APicture.Bitmap.PixelFormat := pf32bit;
    APicture.Bitmap.SetSize(AWidth, AHeight);
    Desc := APicture.Bitmap.RawImage.Description;

    if (Desc.BitsPerPixel = 32) and (Desc.ByteOrder = riboLSBFirst) and
       (Desc.BlueShift = 0) and (Desc.GreenShift = 8) and
       (Desc.RedShift = 16) and (Desc.AlphaShift = 24) then
    begin
      for Y := 0 to AHeight - 1 do
      begin
        Src := AData + Y * AWidth * 4;
        Dst := APicture.Bitmap.ScanLine[Y];
        if AIsBGRA then
          Move(Src^, Dst^, AWidth * 4)
        else
          for X := 0 to AWidth - 1 do
          begin
            Dst[0] := Src[2];
            Dst[1] := Src[1];
            Dst[2] := Src[0];
            Dst[3] := Src[3];
            Inc(Src, 4);
            Inc(Dst, 4);
          end;
      end;
      Exit;
    end;
  finally
    APicture.Bitmap.EndUpdate;
  end;

  RawImg.Init;
  RawImg.Description.Init_BPP32_B8G8R8A8_BIO_TTB(AWidth, AHeight);
  RawImg.CreateData(True);

  IntfImg := TLazIntfImage.Create(0, 0);
  try
    IntfImg.SetRawImage(RawImg);
    Src := AData;
    for Y := 0 to AHeight - 1 do
      for X := 0 to AWidth - 1 do
      begin
        if AIsBGRA then
        begin
          Col.Blue  := Src[0] or (Src[0] shl 8);
          Col.Green := Src[1] or (Src[1] shl 8);
          Col.Red   := Src[2] or (Src[2] shl 8);
        end
        else
        begin
          Col.Red   := Src[0] or (Src[0] shl 8);
          Col.Green := Src[1] or (Src[1] shl 8);
          Col.Blue  := Src[2] or (Src[2] shl 8);
        end;
        Col.Alpha := Src[3] or (Src[3] shl 8);
        IntfImg.Colors[X, Y] := Col;
        Inc(Src, 4);
      end;

    APicture.Bitmap.LoadFromIntfImage(IntfImg);
  finally
    IntfImg.Free;
  end;
end;

function LoadDcImageToPicture(const AImage: TDcImage; APicture: TPicture): Boolean;
var
  W, H: Integer;
  Stream: TMemoryStream;
  ABitmap: Graphics.TBitmap;
  {$IFDEF MSWINDOWS}
  ARawImage: TRawImage;
  {$ENDIF}
begin
  Result := False;
  try
    if (AImage.Data = nil) then
    begin
      APicture.Clear;
      Exit(True);
    end;

    case AImage.Format of
      DC_IMAGE_FORMAT_FILE:
        begin
          if (PAnsiChar(AImage.Data)^ = #0) then
          begin
            APicture.Clear;
            Result := True;
          end
          else if Assigned(PixMapManager) then
          begin
            if AImage.Size > 0 then
              ABitmap := PixMapManager.LoadBitmapEnhanced(StrPas(PAnsiChar(AImage.Data)), Integer(AImage.Size), True, clNone)
            else
              ABitmap := PixMapManager.LoadBitmapEnhanced(StrPas(PAnsiChar(AImage.Data)), 32, False, clNone);

            if Assigned(ABitmap) then
            try
              APicture.Bitmap.Assign(ABitmap);
              Result := True;
            finally
              ABitmap.Free;
            end;
          end;
        end;

      DC_IMAGE_FORMAT_BINARY:
        if (AImage.Size > 0) then
        begin
          Stream := TMemoryStream.Create;
          try
            Stream.WriteBuffer(AImage.Data^, AImage.Size);
            Stream.Position := 0;
            APicture.LoadFromStream(Stream);
            Result := True;
          finally
            Stream.Free;
          end;
        end;

      DC_IMAGE_FORMAT_RGBA32,
      DC_IMAGE_FORMAT_BGRA32:
        begin
          W := Lo(UInt32(AImage.Size));
          H := Hi(UInt32(AImage.Size));
          if (W > 0) and (H > 0) then
          begin
            LoadRawPixelsToPicture(PByte(AImage.Data), W, H,
              AImage.Format = DC_IMAGE_FORMAT_BGRA32, APicture);
            Result := True;
          end;
        end;

      {$IFDEF MSWINDOWS}
      DC_IMAGE_FORMAT_HANDLE:
        begin
          if RawImage_FromBitmap(ARawImage, HBITMAP(AImage.Data), 0) then
          begin
            APicture.Bitmap.LoadFromRawImage(ARawImage, False);
            Result := True;
          end;
        end;
      {$ENDIF}
    end;
  finally
    if Assigned(AImage.Free) and (AImage.Data <> nil) then
      AImage.Free(AImage.Data);
  end;
end;

function SendDlgMsg(pDlg: PtrUInt; DlgItemName: PAnsiChar; Msg, wParam, lParam: PtrInt): PtrInt; dcpcall;
var
  Key: Word;
  Index: Integer;
  AText: String;
  Pic: TPicture;
  Component: TComponent;
  lText: PAnsiChar absolute lParam;
  wText: PAnsiChar absolute wParam;
  pResult: Pointer absolute Result;
  DialogBox: TDialogBox absolute pDlg;
  Control: TControl absolute Component;
begin
  // find component by name
  Component:= DialogBox.GetComponent(DlgItemName);
  if (Component = nil) then Exit(-1);
  // process message
  case Msg of
  DM_CLOSE:
    begin
      with DialogBox do
      begin
        if wParam <> -1 then
          ModalResult:= wParam;
        if Assigned(Parent) or (ParentWindow <> 0) then
        begin
          if Assigned(FDlgProc) then
            FDlgProc(FSelf, PAnsiChar(Name), DN_CLOSE, 0, 0);
          Release;
        end
        else
          Close;
      end;
    end;
  DM_ENABLE:
    begin
      if (Component is TTimer) then
      begin
        Result:= PtrInt(TTimer(Component).Enabled);
        if wParam <> -1 then
          TTimer(Component).Enabled:= Boolean(wParam);
      end
      else if (Component is TMenuItem) then
      begin
        Result:= PtrInt(TMenuItem(Component).Enabled);
        if wParam <> -1 then
          TMenuItem(Component).Enabled:= Boolean(wParam);
      end
      else begin
        Result:= PtrInt(Control.Enabled);
        if wParam <> -1 then
          Control.Enabled:= Boolean(wParam);
      end;
    end;
  DM_GETCHECK:
    begin
      if Control is TCheckBox then
        Result:= PtrInt((Control as TCheckBox).State)
      else if Control is TRadioButton then
        Result := PtrInt((Control as TRadioButton).Checked)
      else if Component is TMenuItem then
        Result:= PtrInt((Component as TMenuItem).Checked);
    end;
  DM_GETDLGBOUNDS:
    begin
      with DialogBox do
      begin
        FRect.Left:= DialogBox.Left;
        FRect.Top:= DialogBox.Top;
        FRect.Right:= DialogBox.Left + DialogBox.Width;
        FRect.Bottom:= DialogBox.Top + DialogBox.Height;
        pResult:= @FRect;
      end;
    end;
  DM_GETDLGDATA:
    begin
      Result:= DialogBox.Tag;
    end;
  DM_GETDROPPEDDOWN:
    begin
      if Control is TComboBox then
        Result:= PtrInt((Control as TComboBox).DroppedDown);
    end;
  DM_GETITEMBOUNDS:
    begin
      with DialogBox do
      begin
        FRect.Left:= Control.Left;
        FRect.Top:= Control.Top;
        FRect.Right:= Control.Left + Control.Width;
        FRect.Bottom:= Control.Top + Control.Height;
        pResult:= @FRect;
      end;
    end;
  DM_GETITEMDATA:
    begin
      Result:= Control.Tag;
    end;
  DM_LISTADD:
    begin
      AText:= StrPas(wText);
      if Control is TComboBox then
        Result:= TComboBox(Control).Items.AddObject(AText, TObject(lText))
      else if Control is TListBox then
        Result:= TListBox(Control).Items.AddObject(AText, TObject(lText))
      else if Control is TMemo then
        Result:= TMemo(Control).Lines.AddObject(AText, TObject(lText))
      else if Control is TSynEdit then
        Result:= TSynEdit(Control).Lines.AddObject(AText, TObject(lText));
    end;
  DM_LISTADDSTR:
    begin
      AText:= StrPas(wText);
      if Control is TComboBox then
        Result:= TComboBox(Control).Items.Add(AText)
      else if Control is TListBox then
        Result:= TListBox(Control).Items.Add(AText)
      else if Control is TMemo then
        Result:= TMemo(Control).Lines.Add(AText)
      else if Control is TSynEdit then
        Result:= TSynEdit(Control).Lines.Add(AText);
    end;
  DM_LISTDELETE:
    begin
      if Control is TComboBox then
        TComboBox(Control).Items.Delete(wParam)
      else if Control is TListBox then
        TListBox(Control).Items.Delete(wParam)
      else if Control is TMemo then
        TMemo(Control).Lines.Delete(wParam)
      else if Control is TSynEdit then
        TSynEdit(Control).Lines.Delete(wParam);
    end;
  DM_LISTINDEXOF:
    begin
      AText:= StrPas(lText);
      if Control is TComboBox then
        Result:= TComboBox(Control).Items.IndexOf(AText)
      else if Control is TListBox then
        Result:= TListBox(Control).Items.IndexOf(AText)
      else if Control is TMemo then
        Result:= TMemo(Control).Lines.IndexOf(AText)
      else if Control is TSynEdit then
        Result:= TSynEdit(Control).Lines.IndexOf(AText);
    end;
  DM_LISTINSERT:
    begin
      AText:= StrPas(lText);
      if Control is TComboBox then
        TComboBox(Control).Items.Insert(wParam, AText)
      else if Control is TListBox then
        TListBox(Control).Items.Insert(wParam, AText)
      else if Control is TMemo then
        TMemo(Control).Lines.Insert(wParam, AText)
      else if Control is TSynEdit then
        TSynEdit(Control).Lines.Insert(wParam, AText);
    end;
  DM_LISTGETCOUNT:
    begin
      if Control is TComboBox then
        Result:= TComboBox(Control).Items.Count
      else if Control is TListBox then
        Result:= TListBox(Control).Items.Count
      else if Control is TMemo then
        Result:= TMemo(Control).Lines.Count
      else if Control is TSynEdit then
        Result:= TSynEdit(Control).Lines.Count;
    end;
  DM_LISTGETDATA:
    begin
      if Control is TComboBox then
        Result:= PtrInt(TComboBox(Control).Items.Objects[wParam])
      else if Control is TListBox then
        Result:= PtrInt(TListBox(Control).Items.Objects[wParam])
      else if Control is TMemo then
        Result:= PtrInt(TMemo(Control).Lines.Objects[wParam])
      else if Control is TSynEdit then
        Result:= PtrInt(TSynEdit(Control).Lines.Objects[wParam]);
    end;
  DM_LISTGETITEM:
    begin
      with DialogBox do
      begin
        if Control is TComboBox then
          FText:= TComboBox(Control).Items[wParam]
        else if Control is TListBox then
          FText:= TListBox(Control).Items[wParam]
        else if Control is TMemo then
          FText:= TMemo(Control).Lines[wParam]
        else if Control is TSynEdit then
          FText:= TSynEdit(Control).Lines[wParam];
        pResult:= PAnsiChar(FText);
      end;
    end;
  DM_LISTGETITEMINDEX:
    begin
      Result:= -1;
      if Control is TComboBox then
        Result:= TComboBox(Control).ItemIndex
      else if Control is TListBox then
        Result:= TListBox(Control).ItemIndex
      else if Control is TRadioGroup then
        Result:= TRadioGroup(Control).ItemIndex;
    end;
  DM_LISTSETITEMINDEX:
    begin
      if Control is TComboBox then
        TComboBox(Control).ItemIndex:= wParam
      else if Control is TListBox then
        TListBox(Control).ItemIndex:= wParam
      else if Control is TRadioGroup then
        TRadioGroup(Control).ItemIndex:= wParam;
    end;
  DM_LISTUPDATE:
    begin
      AText:= StrPas(lText);
      if Control is TComboBox then
        TComboBox(Control).Items[wParam]:= AText
      else if Control is TListBox then
        TListBox(Control).Items[wParam]:= AText
      else if Control is TMemo then
        TMemo(Control).Lines[wParam]:= AText
      else if Control is TSynEdit then
        TSynEdit(Control).Lines[wParam]:= AText;
    end;
  DM_LISTCLEAR:
    begin
      if Control is TComboBox then
        TComboBox(Control).Clear
      else if Control is TListBox then
        TListBox(Control).Clear
      else if Control is TMemo then
        TMemo(Control).Clear
      else if Control is TSynEdit then
        TSynEdit(Control).Clear;
    end;
  DM_GETTEXT:
    begin
      with DialogBox do
      begin
        if Control is TButton then
          FText:= TButton(Control).Caption
        else if Control is TComboBox then
          FText:= TComboBox(Control).Text
        else if Control is TCheckBox then
          FText:= TCheckBox(Control).Caption
        else if Control is TMemo then
          FText:= TMemo(Control).Text
        else if Control is TEdit then
          FText:= TEdit(Control).Text
        else if Control is TGroupBox then
          FText:= TGroupBox(Control).Caption
        else if Control is TLabel then
          FText:= TLabel(Control).Caption
        else if Control is TFileNameEdit then
          FText:= TFileNameEdit(Control).Text
        else if Component is TMenuItem then
          FText:= TMenuItem(Component).Caption
        else if Component is TJSONPropStorage then
        begin
          if (wParam <> 0) then
          begin
            AText:= StrPas(wText);
            Index:= TJSONPropStorage(Component).StoredValues.IndexOf(AText);
            if Index < 0 then
            begin
              with TStoredValue(TJSONPropStorage(Component).StoredValues.Add) do
                Name:= AText;
              TJSONPropStorage(Component).Restore;
              Index:= TJSONPropStorage(Component).StoredValues.IndexOf(AText);
            end;
            if (Index >= 0) and (TJSONPropStorage(Component).StoredValues[Index].Value <> '') then
            begin
              FText:= TJSONPropStorage(Component).StoredValues[Index].Value;
              pResult:= PAnsiChar(FText);
            end;
          end;
        end
        else begin
          FText:= TControlProtected(Control).Text
        end;
        pResult:= PAnsiChar(FText);
      end;
    end;
  DM_KEYDOWN:
    begin
      Key:= wParam;
      DialogBox.KeyDown(Key, GetKeyShiftState);
      Result:= Key;
    end;
  DM_KEYUP:
    begin
      Key:= wParam;
      DialogBox.KeyUp(Key, GetKeyShiftState);
      Result:= Key;
    end;
  DM_REDRAW:
    begin
      DialogBox.Repaint;
    end;
  DM_SETCHECK:
    begin
      if Component is TCheckBox then
      begin
        Result:= PtrInt((Component as TCheckBox).State);
        (Component as TCheckBox).State:= TCheckBoxState(wParam);
      end
      else if Component is TRadioButton then
      begin
        Result:= PtrInt((Component as TRadioButton).Checked);
        (Component as TRadioButton).Checked:= Boolean(wParam);
      end
      else if Component is TMenuItem then
      begin
        Result:= PtrInt((Component as TMenuItem).Checked);
        (Component as TMenuItem).Checked:= Boolean(wParam);
      end;
    end;
  DM_LISTSETDATA:
    begin
      if Control is TComboBox then
        TComboBox(Control).Items.Objects[wParam]:= TObject(lText)
      else if Control is TListBox then
        TListBox(Control).Items.Objects[wParam]:= TObject(lText)
      else if Control is TMemo then
        TMemo(Control).Lines.Objects[wParam]:= TObject(lText)
      else if Control is TSynEdit then
        TSynEdit(Control).Lines.Objects[wParam]:= TObject(lText);
    end;
  DM_SETDLGBOUNDS:
    begin
      with DialogBox do
      begin
        FRect:= PRect(wText)^;
        DialogBox.Left:= FRect.Left;
        DialogBox.Top:= FRect.Top;
        DialogBox.Width:= FRect.Right - FRect.Left;
        DialogBox.Height:= FRect.Bottom - FRect.Top;
      end;
    end;
  DM_SETDLGDATA:
    begin
      Result:= DialogBox.Tag;
      DialogBox.Tag:= wParam;
    end;
  DM_SETDROPPEDDOWN:
    begin
      if Control is TComboBox then
        (Control as TComboBox).DroppedDown:= Boolean(wParam);
    end;
  DM_SETFOCUS:
    begin
      if Control.Visible then
        (Control as TWinControl).SetFocus;
    end;
  DM_SETITEMBOUNDS:
    begin
      with DialogBox do
      begin
        FRect:= PRect(wText)^;
        Control.Left:= FRect.Left;
        Control.Top:= FRect.Top;
        Control.Width:= FRect.Right - FRect.Left;
        Control.Height:= FRect.Bottom - FRect.Top;
      end;
    end;
  DM_SETITEMDATA:
    begin
      Control.Tag:= wParam;
    end;
  DM_SETMAXTEXTLENGTH:
    begin
      Result:= -1;
      if Control is TComboBox then
        begin
          Result:= (Control as TComboBox).MaxLength;
          (Control as TComboBox).MaxLength:= wParam;
        end;
      if Control is TEdit then
        begin
          Result:= (Control as TEdit).MaxLength;
          (Control as TEdit).MaxLength:= wParam;
        end;
    end;
  DM_SETTEXT:
    begin
      AText:= StrPas(wText);
      if Control is TButton then
        TButton(Control).Caption:= AText
      else if Control is TComboBox then
        TComboBox(Control).Text:= AText
      else if Control is TCheckBox then
        TCheckBox(Control).Caption:= AText
      else if Control is TMemo then
        TMemo(Control).Text:= AText
      else if Control is TEdit then
        TEdit(Control).Text:= AText
      else if Control is TGroupBox then
        TGroupBox(Control).Caption:= AText
      else if Control is TLabel then
        TLabel(Control).Caption:= AText
      else if Control is TFileNameEdit then
        TFileNameEdit(Control).Text:= AText
      else if Component is TJSONPropStorage then
      begin
        if (wParam <> 0) then
        begin
          AText:= StrPas(PAnsiChar(wParam));
          Index:= TJSONPropStorage(Component).StoredValues.IndexOf(AText);
          if (lParam = 0) then
          begin
            if Index >= 0 then
              TJSONPropStorage(Component).StoredValues.Delete(Index);
          end
          else if Index >= 0 then
            TJSONPropStorage(Component).StoredValues[Index].Value:= StrPas(lText)
          else
            with TStoredValue(TJSONPropStorage(Component).StoredValues.Add) do
            begin
              Name:= AText;
              Value:= StrPas(lText);
            end;
        end;
      end
      else begin
        TControlProtected(Control).Text:= AText;
      end;
    end;
  DM_SHOWDIALOG:
    begin
      if wParam = 0 then
        DialogBox.Hide;
      if wParam = 1 then
        DialogBox.Show;
    end;
  DM_SHOWITEM:
    begin
      if Component is TMenuItem then
      begin
        Result:= PtrInt(TMenuItem(Component).Visible);
        if wParam <> -1 then
          TMenuItem(Component).Visible:= Boolean(wParam);
      end
      else if Component is TPopupMenu then
      begin
        if (wParam = -1) and (lParam = -1) then
          TPopupMenu(Component).PopUp
        else
          TPopupMenu(Component).PopUp(Integer(wParam), Integer(lParam));
        Result:= 1;
      end
      else begin
        Result:= PtrInt(Control.Visible);
        if wParam <> -1 then
          Control.Visible:= Boolean(wParam);
      end;
    end;
  DM_SETPROGRESSVALUE:
    begin
      if (Control is TProgressBar) then
      begin
        TProgressBar(Control).Position:= wParam;
      end;
    end;
  DM_SETPROGRESSSTYLE:
    begin
      if (Control is TProgressBar) then
      begin
        TProgressBar(Control).Style:= TProgressBarStyle(wParam);
      end;
    end;
  DM_SETPASSWORDCHAR:
    begin
      if (Control is TCustomEdit) then
      begin
        TCustomEdit(Control).PasswordChar:= Char(wParam);
      end;
    end;
  DM_TIMERSETINTERVAL:
    begin
      if (Component is TTimer) then
      begin
        TTimer(Component).Interval:= wParam;
      end;
    end;
  DM_SETIMAGE:
    begin
      if (Control is TImage) then
      begin
        try
          if (lParam = 0) then
          begin
            TImage(Control).Picture.Clear;
            Result:= 1;
          end
          else if LoadDcImageToPicture(PDcImage(lParam)^, TImage(Control).Picture) then
            Result:= 1;
        except
          Result:= 0;
        end;
      end
      else if (Control is TCustomBitBtn) then
      begin
        try
          if (lParam = 0) then
          begin
            TCustomBitBtn(Control).Glyph.Clear;
            Result:= 1;
          end
          else begin
            Pic:= TPicture.Create;
            try
              if LoadDcImageToPicture(PDcImage(lParam)^, Pic) then
              begin
                TCustomBitBtn(Control).Glyph.Assign(Pic.Bitmap);
                Result:= 1;
              end;
            finally
              Pic.Free;
            end;
          end;
        except
          Result:= 0;
        end;
      end;
    end;
  DM_ENABLEREDRAW:
    begin
      if (Component is TCustomListBox) then
      begin
        if (wParam = 0) then TCustomListBox(Component).Items.BeginUpdate
        else TCustomListBox(Component).Items.EndUpdate;
        Result:= 1;
      end
      else if (Component is TCustomComboBox) then
      begin
        if (wParam = 0) then TCustomComboBox(Component).Items.BeginUpdate
        else TCustomComboBox(Component).Items.EndUpdate;
        Result:= 1;
      end
      else if (Component is TCustomMemo) then
      begin
        if (wParam = 0) then TCustomMemo(Component).Lines.BeginUpdate
        else TCustomMemo(Component).Lines.EndUpdate;
        Result:= 1;
      end
      else if (Component is TSynEdit) then
      begin
        if (wParam = 0) then TSynEdit(Component).Lines.BeginUpdate
        else TSynEdit(Component).Lines.EndUpdate;
        Result:= 1;
      end
      else if (Component is TWinControl) then
      begin
        if (wParam = 0) then TWinControl(Component).DisableAlign
        else TWinControl(Component).EnableAlign;
        Result:= 1;
      end;
    end;
  DM_GETFOCUS:
    begin
      with DialogBox do
      begin
        if Assigned(ActiveControl) then
        begin
          FText:= ActiveControl.Name;
          pResult:= PAnsiChar(FText);
        end;
      end;
    end;
  DM_GETSELECTION:
    begin
      if (Control is TCustomEdit) then
      begin
        if (wParam <> 0) then PInteger(wParam)^:= TCustomEdit(Control).SelStart;
        if (lParam <> 0) then PInteger(lParam)^:= TCustomEdit(Control).SelLength;
        Result:= 1;
      end
      else if (Control is TSynEdit) then
      begin
        if (wParam <> 0) then PInteger(wParam)^:= TSynEdit(Control).SelStart - 1;
        if (lParam <> 0) then PInteger(lParam)^:= TSynEdit(Control).SelEnd - TSynEdit(Control).SelStart;
        Result:= 1;
      end;
    end;
  DM_SETSELECTION:
    begin
      if (Control is TCustomEdit) then
      begin
        TCustomEdit(Control).SelStart:= Integer(wParam);
        TCustomEdit(Control).SelLength:= Integer(lParam);
        Result:= 1;
      end
      else if (Control is TSynEdit) then
      begin
        TSynEdit(Control).SelStart:= Integer(wParam) + 1;
        TSynEdit(Control).SelEnd:= Integer(wParam) + 1 + Integer(lParam);
        Result:= 1;
      end;
    end;
  DM_REPLACESEL:
    begin
      if (Control is TCustomEdit) then
      begin
        if (lParam <> 0) then
          TCustomEdit(Control).SelText:= StrPas(lText)
        else
          TCustomEdit(Control).SelText:= '';
        Result:= 1;
      end
      else if (Control is TSynEdit) then
      begin
        if (lParam <> 0) then
          TSynEdit(Control).SelText:= StrPas(lText)
        else
          TSynEdit(Control).SelText:= '';
        Result:= 1;
      end;
    end;
  else
    begin
      if (Msg >= DM_USER) and Assigned(DialogBox.FDlgProc) then
        Result:= DialogBox.FDlgProc(DialogBox.FSelf, DlgItemName, Msg, wParam, lParam);
    end;
  end;
end;

function SetProperty(pDlg: UIntPtr; DlgItemName, PropName: PAnsiChar; PropValue: Pointer; PropType: Integer): PtrInt; dcpcall;
var
  Component: TComponent;
  DialogBox: TDialogBox absolute pDlg;
begin
  // find component by name
  Component:= DialogBox.GetComponent(DlgItemName);
  if (Component = nil) then
    Result:= -1
  else begin
    Result:= PtrInt(DialogBox.SetProperty(Component, PropName, PropValue, PropType));
  end;
end;

function GetProperty(pDlg: UIntPtr; DlgItemName, PropName: PAnsiChar; PropValue: Pointer; PropType, PropSize: Integer): PtrInt; dcpcall;
var
  Component: TComponent;
  DialogBox: TDialogBox absolute pDlg;
begin
  // find component by name
  Component:= DialogBox.GetComponent(DlgItemName);
  if (Component = nil) then
    Result:= -1
  else begin
    Result:= PtrInt(DialogBox.GetProperty(Component, PropName, PropValue, PropType, PropSize));
  end;
end;

function CreateComponent(pDlg: UIntPtr; Parent, DlgItemName, DlgItemClass: PAnsiChar; Reserved: Pointer): UIntPtr; dcpcall;
var
  AParent: TComponent;
  AClass: TPersistentClass;
  DialogBox: TDialogBox absolute pDlg;
  Component: TComponent absolute Result;
begin
  Result:= 1;
  if Assigned(DialogBox.FindComponent(DlgItemName)) then
  begin
    DCDebug(Format('CreateComponent: component "%s" already exists', [DlgItemName]));
    Exit(0);
  end;
  AClass:= GetClass(DlgItemClass);
  if (AClass = nil) then
  begin
    DCDebug(Format('CreateComponent: GetClass(%s)  = nil', [DlgItemClass]));
    Exit(0);
  end
  else
  begin
    Component:= TComponent(TComponentClass(AClass).Create(DialogBox));
    Component.Name:= DlgItemName;
    if Component is TJSONPropStorage then
    begin
      TJSONPropStorage(Component).JSONFileName:= IncludeTrailingPathDelimiter(gpCfgDir) + ExtractFileNameOnly(DialogBox.FModuleName) + JSON_SUFFIX
    end
    else if Component is TMenuItem then
    begin
      TMenuItem(Component).OnClick:= @DialogBox.ControlClick;
      AParent:= DialogBox.GetComponent(Parent);
      if Assigned(AParent) then
      begin
        if AParent is TMenu then
          TMenu(AParent).Items.Add(TMenuItem(Component))
        else if AParent is TMenuItem then
          TMenuItem(AParent).Add(TMenuItem(Component));
      end;
    end;
    if Component is TControl then
    begin
      AParent:= DialogBox.GetComponent(Parent);
      if Assigned(AParent) and (AParent is TWinControl) then
      begin
        TControl(Component).Parent:= TWinControl(AParent);
      end;
    end;
  end;
end;

function DestroyComponent(pDlg: UIntPtr; DlgItemName: PAnsiChar): PtrInt; dcpcall;
var
  Component: TComponent;
  DialogBox: TDialogBox absolute pDlg;
begin
  Result := 0;
  if (DlgItemName = nil) then
    Exit;

  // find component by name
  Component:= DialogBox.GetComponent(DlgItemName);
  if not Assigned(Component) or (Component = DialogBox) then
    Exit;

  Component.Free;
  Result:= 1;
end;

{ TDialogBox }

procedure TDialogBox.ProcessResource;
begin
  if not InitResourceComponent(Self, TForm) then
    if RequireDerivedFormResource then
      raise EResNotFound.CreateFmt(rsFormResourceSNotFoundForResourcelessFormsCreateNew, [ClassName])
  else
    DCDebug(Format(rsFormResourceSNotFoundForResourcelessFormsCreateNew, [ClassName]));
end;

function TDialogBox.InitResourceComponent(Instance: TComponent; RootAncestor: TClass): Boolean;

  function InitComponent(ClassType: TClass): Boolean;
  var
    Stream: TStream;
    Reader: TReader;
    DestroyDriver: Boolean;
    Driver: TAbstractObjectReader;
  begin
    Result := False;
    if (ClassType = TComponent) or (ClassType = RootAncestor) then
      Exit;
    if Assigned(ClassType.ClassParent) then
      Result := InitComponent(ClassType.ClassParent);

    Stream := TStringStream.Create(FLRSData);

    try
      //DCDebug('Form Stream "', ClassType.ClassName, '"');
      DestroyDriver := False;
      Reader := CreateLRSReader(Stream, DestroyDriver);
      if Assigned(FTranslator) then begin
        Reader.OnReadStringProperty:= @FTranslator.TranslateStringProperty;
      end;
      Reader.OnFindMethod:= @FindDlgMethod;
      try
        Reader.ReadRootComponent(Instance);
      finally
        Driver := Reader.Driver;
        Reader.Free;
        if DestroyDriver then
          Driver.Free;
      end;
    finally
      Stream.Free;
    end;
    Result := True;
  end;

begin
  if Instance.ComponentState * [csLoading, csInline] <> []
  then begin
    // global loading not needed
    Result := InitComponent(Instance.ClassType);
  end
  else try
    BeginGlobalLoading;
    Result := InitComponent(Instance.ClassType);
    NotifyGlobalLoading;
  finally
    EndGlobalLoading;
  end;
end;

constructor TDialogBox.Create(const LRSData: String; DlgProc: TDlgProc; const AModuleName: String = ''; AFloating: Boolean = False);
var
  Path: String;
  Language: String;
  FileName: String;
begin
  FLRSData:= LRSData;
  FDlgProc:= DlgProc;
  FSelf:= UIntPtr(Self);

  if AModuleName <> '' then
    FModuleName:= AModuleName
  else
    FModuleName:= mbGetModuleName(DlgProc);

  Path:= ExtractFilePath(FModuleName) + 'language' + PathDelim;
  Language:= ExtractFileExt(ExtractFileNameOnly(gPOFileName));
  FileName:= Path + ExtractFileNameOnly(FModuleName) + Language + '.po';
  if mbFileExists(FileName) then FTranslator:= TTranslator.Create(FileName);

  FInfoList:= TStringList.Create;
  FInfoList.OwnsObjects:= True;
  FPropsStorage:= TPropsStorage.Create;
  FPropsStorage.OnReadString:= @ReadPropValue;
  FPropsStorage.OnWriteString:= @WritePropValue;

  FFloating := AFloating;
  if not Assigned(OnShow) then
    OnShow := @DialogBoxShow;
  if not Assigned(OnClose) then
    OnClose := @DialogBoxClose;

  inherited Create(Screen.ActiveForm);
end;

destructor TDialogBox.Destroy;
begin
  inherited Destroy;
  FPropsStorage.Free;
  FTranslator.Free;
  FInfoList.Free;
end;

procedure TDialogBox.Loaded;
var
  I: Integer;
  AFileName: String;
  AStorage: TJSONPropStorage;
  AButton: TCustomButton;
begin
  inherited Loaded;
  for I := 0 to ComponentCount - 1 do
  begin
    if Components[I] is TJSONPropStorage then
    begin
      AStorage := TJSONPropStorage(Components[I]);
      if AStorage.JSONFileName = '' then
      begin
        AFileName := ExtractFileNameOnly(FModuleName);
        AStorage.JSONFileName := IncludeTrailingPathDelimiter(gpCfgDir) + AFileName + JSON_SUFFIX;
      end
      else if ExtractFilePath(AStorage.JSONFileName) = '' then
        AStorage.JSONFileName := IncludeTrailingPathDelimiter(gpCfgDir) + AStorage.JSONFileName;
    end
    else if FFloating and (Components[I] is TCustomButton) then
    begin
      AButton := TCustomButton(Components[I]);
      if AButton.ModalResult <> mrNone then
      begin
        DCDebug('%s (%s) has ModalResult=%d with floating dialog', [AButton.Name, Name, AButton.ModalResult]);
        if not Assigned(AButton.OnClick) then
          AButton.OnClick := @ControlClick;
      end;
    end;
  end;
end;


procedure TDialogBox.WritePropValue(const ASection, Item, Value: String);
begin
  FPropValue:= Value;
end;

function TDialogBox.ReadPropValue(const ASection, Item, Default: String): String;
begin
  Result:= FPropValue;
end;

function TDialogBox.GetComponent(const AName: PAnsiChar): TComponent;
begin
  if (AName = nil) then
    Result:= Self
  else begin
    Result:= Self.FindComponent(AName);
  end;
end;

function TDialogBox.FindPropInfo(var AObject: TObject; const AName: String): PPropInfo;
var
  PropName: String;
  FullName: String;
  Index, J: Integer;
  Props: TPropInfoList;
  ANames: TStringArray;
begin
  FullName:= TComponent(AObject).Name;
  ANames:= AName.Split(['.'], TStringSplitOptions.ExcludeEmpty);
  for J:= 0 to High(ANames) do
  begin
    FPropsStorage.AObject:= AObject;
    Index:= FInfoList.IndexOf(FullName);
    if Index >= 0 then
      Props:= TPropInfoList(FInfoList.Objects[Index])
    else begin
      Props:= TPropInfoList.Create(AObject, tkAny - [tkUnknown]);
      FInfoList.AddObject(FullName, Props);
    end;
    PropName:= ANames[J];
    Result:= Props.Find(PropName);
    if (Result = nil) then Break;
    if (J < High(ANames)) then
    begin
      if Result^.PropType^.Kind <> tkClass then Exit(nil);
      AObject:= GetObjectProp(AObject, PropName);
      if (AObject = nil) then Exit(nil);
      FullName+= '.' + PropName;
    end;
  end;
end;

function TDialogBox.SetProperty(AComponent: TComponent; const AName: String;
  AValue: Pointer; AType: Integer): Boolean;
var
  sValue: String;
  Highl: TdmHighl;
  Method: TMethod;
  AObject: TObject;
  PropInfo: PPropInfo;
  Address: CodePointer;
  Highlighter: TSynCustomHighlighter;
begin
  Result:= False;
  AObject:= AComponent;

  if (AObject is TSynEdit) and (SameText(AName, 'Syntax') or SameText(AName, 'Highlighter')) then
  begin
    if Assigned(dmHighl) and (AType = TK_STRING) then
    begin
      Highl:= TdmHighl(TSynEdit(AObject).FindComponent('SynHighl'));
      if Highl = nil then
      begin
        Highl:= dmHighl.Clone;
        Highl.Name:= 'SynHighl';
        Highl.Owner.RemoveComponent(Highl);
        TSynEdit(AObject).InsertComponent(Highl);
      end;
      sValue:= StrPas(PAnsiChar(AValue));
      Highlighter:= TSynCustomHighlighter(Highl.SynHighlighterHashList.Data[sValue]);
      if Highlighter = nil then
        Highlighter:= Highl.GetHighlighter(TSynEdit(AObject), sValue);
      Highl.SetHighlighter(TSynEdit(AObject), Highlighter);
      Exit(True);
    end;
    Exit;
  end;

  PropInfo:= FindPropInfo(AObject, AName);
  if Assigned(PropInfo) then
  begin
    case AType of
      TK_BOOL:
        begin
          Result:= (PropInfo^.PropType^.Kind = tkBool);
          if Result then SetOrdProp(AObject, PropInfo, PInt32(AValue)^);
        end;
      TK_INT32:
        begin
          Result:= (PropInfo^.PropType^.Kind = tkInteger);
          if Result then SetOrdProp(AObject, PropInfo, PInt32(AValue)^);
        end;
      TK_INT64:
        begin
          Result:= (PropInfo^.PropType^.Kind = tkInt64);
          if Result then SetOrdProp(AObject, PropInfo, PInt64(AValue)^);
        end;
      TK_FLOAT:
        begin
          Result:= (PropInfo^.PropType^.Kind = tkFloat);
          if Result then SetFloatProp(AObject, PropInfo, PDouble(AValue)^);
        end;
      TK_STRING:
        begin
          if (PropInfo^.PropType^.Kind = tkMethod) then
          begin
            Address:= ResolveMethodAddress(PAnsiChar(AValue));
            if Assigned(Address) then
            begin
              Result:= True;
              Method.Data:= Self;
              Method.Code:= Address;
              SetMethodProp(AObject, AName, Method);
            end;
          end
          else begin
            Result:= True;
            FPropValue:= StrPas(PAnsiChar(AValue));
            FPropsStorage.LoadAnyProperty(PropInfo);
          end;
        end;
    end;
  end;
end;

function TDialogBox.GetProperty(AComponent: TComponent; const AName: String;
  AValue: Pointer; AType, ASize: Integer): Boolean;
var
  Method: TMethod;
  AObject: TObject;
  PropInfo: PPropInfo;
  Props: TPropInfoList;
  AControl: TWinControl;
begin
  Result:= False;
  AObject:= AComponent;

  if (AObject is TWinControl) and SameText(AName, 'Handle') then
  begin
    if AType = TK_INT64 then
    begin
      PInt64(AValue)^:= Int64(TWinControl(AObject).Handle);
      Exit(True);
    end;
    Exit;
  end;

  if (AObject is TWinControl) and SameText(AName, 'ParentFormClass') then
  begin
    if (AType = TK_STRING) and (ASize > 0) then
    begin
      AControl := TWinControl(AObject).Parent;
      while Assigned(AControl) do
      begin
        if (AControl is TCustomForm) then
        begin
          StrPLCopy(PAnsiChar(AValue), AControl.ClassName, ASize - 1);
          Exit(True);
        end;
        AControl := AControl.Parent;
      end;
      StrPLCopy(PAnsiChar(AValue), '', ASize - 1);
      Exit(True);
    end;
    Exit;
  end;

  PropInfo:= FindPropInfo(AObject, AName);
  if Assigned(PropInfo) then
  begin
    case AType of
      TK_BOOL:
        begin
          Result:= (PropInfo^.PropType^.Kind = tkBool) and (ASize = SizeOf(Int32));
          if Result then PInt32(AValue)^:= Int32(GetOrdProp(AObject, PropInfo));
        end;
      TK_INT32:
        begin
          Result:= (PropInfo^.PropType^.Kind = tkInteger) and (ASize = SizeOf(Int32));
          if Result then PInt32(AValue)^:= Int32(GetOrdProp(AObject, PropInfo));
        end;
      TK_INT64:
        begin
          Result:= (PropInfo^.PropType^.Kind = tkInt64) and (ASize = SizeOf(Int64));
          if Result then PInt64(AValue)^:= GetOrdProp(AObject, PropInfo);
        end;
      TK_FLOAT:
        begin
          Result:= (PropInfo^.PropType^.Kind = tkFloat) and (ASize = SizeOf(Double));
          if Result then PDouble(AValue)^:= Double(GetFloatProp(AObject, PropInfo));
        end;
      TK_STRING:
        begin
          if (PropInfo^.PropType^.Kind = tkMethod) then
          begin
            Method:= GetMethodProp(AObject, PropInfo);
            FPropValue:= MethodName(Method.Code);
          end
          else begin
            FPropsStorage.StoreAnyProperty(PropInfo);
          end;
          Result:= True;
          StrPLCopy(PAnsiChar(AValue), FPropValue, ASize);
        end;
    end;
  end;
end;

function TDialogBox.ResolveMethodAddress(const AMethodName: String): CodePointer;
begin
  Result := MethodAddress(AMethodName);
  if Assigned(Result) then Exit;

  case AMethodName of
    'ButtonClick', 'EditClick':
      Result := @TDialogBox.ControlClick;
    'EditDblClick':
      Result := @TDialogBox.ControlDblClick;
    'ButtonEnter', 'ComboBoxEnter', 'EditEnter', 'ListBoxEnter':
      Result := @TDialogBox.ControlEnter;
    'ButtonExit', 'ComboBoxExit', 'EditExit', 'ListBoxExit':
      Result := @TDialogBox.ControlExit;
    'ButtonKeyDown', 'ComboBoxKeyDown', 'EditKeyDown', 'ListBoxKeyDown':
      Result := @TDialogBox.ControlKeyDown;
    'ButtonKeyUp', 'ComboBoxKeyUp', 'EditKeyUp', 'ListBoxKeyUp':
      Result := @TDialogBox.ControlKeyUp;
  end;
end;

procedure TDialogBox.FindDlgMethod(Reader: TReader; const AMethodName: string;
  var Address: CodePointer; var Error: Boolean);
begin
  if Address = nil then
    Address := ResolveMethodAddress(AMethodName);

  if not Assigned(Address) then
  begin
    DCDebug(Format('[%s] TDialogBox %s (%s): "%s" is not supported, ignored',
      [ExtractFileName(FModuleName), Name, Caption, AMethodName]));
  end;
  Error := False;
end;


procedure TDialogBox.DialogBoxShow(Sender: TObject);
begin
  if Assigned(FDlgProc) then
    FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_INITDIALOG, 0, 0);
end;

procedure TDialogBox.DialogBoxClose(Sender: TObject; var CloseAction: TCloseAction);
begin
  if Assigned(FDlgProc) then
    FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_CLOSE, 0, 0);

  if FFloating then
    CloseAction := caFree;
end;

procedure TDialogBox.ControlClick(Sender: TObject);
begin
  if Assigned(FDlgProc) then
    FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_CLICK, 0, 0);

  if FFloating and (Sender is TCustomButton) and (TCustomButton(Sender).ModalResult <> mrNone) then
    Close;
end;

procedure TDialogBox.ControlDblClick(Sender: TObject);
begin
  if Assigned(FDlgProc) then
    FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_DBLCLICK, 0, 0);
end;

procedure TDialogBox.ControlEnter(Sender: TObject);
begin
  if Assigned(FDlgProc) then
    FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_GOTFOCUS, 0, 0);
end;

procedure TDialogBox.ControlExit(Sender: TObject);
begin
  if Assigned(FDlgProc) then
    FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_KILLFOCUS, 0, 0);
end;

procedure TDialogBox.ControlKeyDown(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if Assigned(FDlgProc) then
    FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_KEYDOWN, PtrInt(@Key), Integer(Shift));
end;

procedure TDialogBox.ControlKeyUp(Sender: TObject; var Key: Word; Shift: TShiftState);
begin
  if Assigned(FDlgProc) then
    FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_KEYUP, PtrInt(@Key), Integer(Shift));
end;

procedure TDialogBox.ControlResize(Sender: TObject);
var
  R: TRect;
begin
  if Assigned(FDlgProc) and (Sender is TControl) then
  begin
    R := TControl(Sender).BoundsRect;
    FDlgProc(UIntPtr(Self), PAnsiChar(TControl(Sender).Name), DN_RESIZE, 0, IntPtr(@R));
  end;
end;

procedure TDialogBox.ComboBoxClick(Sender: TObject);
begin
  if Assigned(FDlgProc) then
  begin
    if Sender is TCustomComboBox then
      FDlgProc(FSelf, PAnsiChar(TCustomComboBox(Sender).Name), DN_CLICK, PtrInt(TCustomComboBox(Sender).ItemIndex), 0)
    else
      ControlClick(Sender);
  end;
end;

procedure TDialogBox.ComboBoxDblClick(Sender: TObject);
begin
  if Assigned(FDlgProc) then
  begin
    if Sender is TCustomComboBox then
      FDlgProc(FSelf, PAnsiChar(TCustomComboBox(Sender).Name), DN_DBLCLICK, PtrInt(TCustomComboBox(Sender).ItemIndex), 0)
    else
      ControlDblClick(Sender);
  end;
end;

procedure TDialogBox.ComboBoxChange(Sender: TObject);
begin
  if Assigned(FDlgProc) then
  begin
    if Sender is TCustomComboBox then
      FDlgProc(FSelf, PAnsiChar(TCustomComboBox(Sender).Name), DN_CHANGE, PtrInt(TCustomComboBox(Sender).ItemIndex), 0)
    else
      FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_CHANGE, 0, 0);
  end;
end;

procedure TDialogBox.EditChange(Sender: TObject);
var
  sText: String;
begin
  if Assigned(FDlgProc) then
  begin
    if Sender is TCustomEdit then
    begin
      sText := TCustomEdit(Sender).Text;
      FDlgProc(FSelf, PAnsiChar(TCustomEdit(Sender).Name), DN_CHANGE, PtrInt(PAnsiChar(sText)), 0);
    end
    else
      FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_CHANGE, 0, 0);
  end;
end;

procedure TDialogBox.EditAcceptPath(Sender: TObject; var Value: String);
begin
  if Assigned(FDlgProc) then
    FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_CLICK, PtrInt(PAnsiChar(Value)), 0);
end;

procedure TDialogBox.ListBoxClick(Sender: TObject);
begin
  if Assigned(FDlgProc) then
  begin
    if Sender is TCustomListBox then
      FDlgProc(FSelf, PAnsiChar(TCustomListBox(Sender).Name), DN_CLICK, PtrInt(TCustomListBox(Sender).ItemIndex), 0)
    else
      ControlClick(Sender);
  end;
end;

procedure TDialogBox.ListBoxDblClick(Sender: TObject);
begin
  if Assigned(FDlgProc) then
  begin
    if Sender is TCustomListBox then
      FDlgProc(FSelf, PAnsiChar(TCustomListBox(Sender).Name), DN_DBLCLICK, PtrInt(TCustomListBox(Sender).ItemIndex), 0)
    else
      ControlDblClick(Sender);
  end;
end;

procedure TDialogBox.ListBoxSelectionChange(Sender: TObject; User: boolean);
begin
  if Assigned(FDlgProc) then
  begin
    if Sender is TCustomListBox then
      FDlgProc(FSelf, PAnsiChar(TCustomListBox(Sender).Name), DN_CHANGE, PtrInt(TCustomListBox(Sender).ItemIndex), 0)
    else
      FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_CHANGE, 0, 0);
  end;
end;

procedure TDialogBox.CheckBoxChange(Sender: TObject);
begin
  if Assigned(FDlgProc) then
  begin
    if Sender is TCheckBox then
      FDlgProc(FSelf, PAnsiChar(TCheckBox(Sender).Name), DN_CHANGE, PtrInt(TCheckBox(Sender).Checked), 0)
    else if Sender is TMenuItem then
      FDlgProc(FSelf, PAnsiChar(TMenuItem(Sender).Name), DN_CHANGE, PtrInt(TMenuItem(Sender).Checked), 0)
    else
      FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_CHANGE, 0, 0);
  end;
end;

procedure TDialogBox.SpinEditChange(Sender: TObject);
begin
  if Assigned(FDlgProc) then
  begin
    if Sender is TSpinEditEx then
      FDlgProc(FSelf, PAnsiChar(TSpinEditEx(Sender).Name), DN_CHANGE, PtrInt(TSpinEditEx(Sender).Value), 0)
    else if Sender is TFloatSpinEditEx then
      FDlgProc(FSelf, PAnsiChar(TFloatSpinEditEx(Sender).Name), DN_CHANGE, PtrInt(Round(TFloatSpinEditEx(Sender).Value)), 0)
    else
      FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_CHANGE, 0, 0);
  end;
end;

procedure TDialogBox.TimerTimer(Sender: TObject);
begin
  if Assigned(FDlgProc) then
    FDlgProc(FSelf, PAnsiChar(TComponent(Sender).Name), DN_TIMER, 0, 0);
end;

{ TDialogBoxData }

procedure TDialogBoxData.ShowDialogBox;
var
  R: TRect;
  UserData: Pointer;
  Dialog: TDialogBox;
  HostControl: TWinControl;
  TagData: PtrInt absolute UserData;
  AFloating: Boolean;
begin
  AFloating := (FParentHandle <> 0) or ((FFlags and DB_ASYNC) <> 0);
  Dialog := TDialogBox.Create(FLRSData, FDlgProc, '', AFloating);
  try
    UserData := FUserData;
    Dialog.Tag := TagData;
    if FParentHandle <> 0 then
    begin
      Dialog.BorderStyle := bsNone;
      if Assigned(Dialog.Owner) then
        Dialog.Owner.RemoveComponent(Dialog);

      HostControl := FindControl(FParentHandle);
      if Assigned(HostControl) then
      begin
        Dialog.Parent := HostControl;
        Dialog.Align := alClient;
      end
      else begin
        Dialog.ParentWindow := FParentHandle;
        if GetClientRect(FParentHandle, R) then
          Dialog.SetBounds(0, 0, R.Right - R.Left, R.Bottom - R.Top);
      end;

      Dialog.Show;
      FDialogHandle := UIntPtr(Dialog);
      DialogResult := True;
    end
    else if AFloating then
    begin
      if Assigned(Dialog.Owner) then
        Dialog.Owner.RemoveComponent(Dialog);
      Dialog.Show;
      DialogResult := True;
    end
    else begin
      DialogResult := (Dialog.ShowModal = mrOK);
      FreeAndNil(Dialog);
    end;
  except
    FreeAndNil(Dialog);
    raise;
  end;
end;


constructor TDialogBoxData.Create(const LRSData: String; DlgProc: TDlgProc;
  UserData: Pointer; Flags: UInt32 = 0);
begin
  inherited Create;
  FLRSData:= LRSData;
  FDlgProc:= DlgProc;
  FUserData:= UserData;
  FFlags:= Flags;
end;

initialization
  RegisterClasses([TTimer, TButton, TBitBtn, TFileNameEdit,
                   TDirectoryEdit, TComboBox, TListBox, TCheckBox,
                   TGroupBox, TLabel, TPanel, TEdit, TMemo, TImage,
                   TSynEdit, TTabSheet, TScrollBox, TRadioGroup,
                   TPageControl, TProgressBar, TDividerBevel,
                   TPopupMenu, TMainMenu, TMenuItem, TSpinEditEx,
                   TFloatSpinEditEx, TJSONPropStorage]);

end.

