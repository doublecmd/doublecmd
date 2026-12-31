{
    Double Commander
    -------------------------------------------------------------------------
    Change file properties dialog

    Copyright (C) 2009-2015 Alexander Koblov (alexx2000@mail.ru)

    This program is free software; you can redistribute it and/or modify
    it under the terms of the GNU General Public License as published by
    the Free Software Foundation; either version 2 of the License, or
    (at your option) any later version.

    This program is distributed in the hope that it will be useful,
    but WITHOUT ANY WARRANTY; without even the implied warranty of
    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
    GNU General Public License for more details.

    You should have received a copy of the GNU General Public License
    along with this program; if not, write to the Free Software
    Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA
}

unit fSetFileProperties;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Forms, Controls, ExtCtrls, StdCtrls, Buttons,
  uFile, uFileProperty, uFileSourceSetFilePropertyOperation, uFileView,
  DCBasicTypes, DCOSUtils, DateTimePicker, LMessages;

type

  { TfrmSetFileProperties }

  TfrmSetFileProperties = class(TForm)
    Bevel2: TBevel;
    Bevel1: TBevel;
    btnCancel: TBitBtn;
    btnCreationTime: TSpeedButton;
    btnLastAccessTime: TSpeedButton;
    btnLastWriteTime: TSpeedButton;
    btnOK: TBitBtn;
    btnLoadFromSource: TButton;
    btnLoadFromTarget: TButton;
    cbExecGroup: TCheckBox;
    cbExecOther: TCheckBox;
    cbExecOwner: TCheckBox;
    cbReadGroup: TCheckBox;
    cbReadOther: TCheckBox;
    cbReadOwner: TCheckBox;
    cbSgid: TCheckBox;
    cbSticky: TCheckBox;
    cbSuid: TCheckBox;
    cbWriteGroup: TCheckBox;
    cbWriteOther: TCheckBox;
    cbWriteOwner: TCheckBox;
    chkArchive: TCheckBox;
    chkCreationTime: TCheckBox;
    chkHidden: TCheckBox;
    chkLastAccessTime: TCheckBox;
    chkLastWriteTime: TCheckBox;
    chkReadOnly: TCheckBox;
    chkRecursive: TCheckBox;
    chkSystem: TCheckBox;
    edtOctal: TEdit;
    gbTimeSamp: TGroupBox;
    gbWinAttributes: TGroupBox;
    gbUnixAttributes: TGroupBox;
    gbLoadAttributes: TGroupBox;
    lblAttrBitsStr: TLabel;
    lblAttrGroupStr: TLabel;
    lblAttrInfo: TLabel;
    lblModeInfo: TLabel;
    lblAttrOtherStr: TLabel;
    lblAttrOwnerStr: TLabel;
    lblAttrText: TLabel;
    lblAttrTextStr: TLabel;
    lblExec: TLabel;
    lblOctal: TLabel;
    lblRead: TLabel;
    lblWrite: TLabel;
    DatesPanel: TPanel;
    ChecksPanel: TPanel;
    ZVCreationDateTime: TDateTimePicker;
    ZVLastWriteDateTime: TDateTimePicker;
    ZVLastAccessDateTime: TDateTimePicker;
    procedure btnCreationTimeClick(Sender: TObject);
    procedure btnLastAccessTimeClick(Sender: TObject);
    procedure btnLastWriteTimeClick(Sender: TObject);
    procedure btnLoadAdvClick(Sender: TObject);
    procedure btnLoadFromClipboardClick(Sender: TObject);
    procedure btnLoadFromSourceClick(Sender: TObject);
    procedure btnLoadFromTargetClick(Sender: TObject);
    procedure SetOtherDateLikeThis(ReferenceZVDateTimePicker:TDateTimePicker);
    procedure btnOKClick(Sender: TObject);
    procedure cbChangeModeClick(Sender: TObject);
    procedure chkChangeAttrClick(Sender: TObject);
    procedure chkCreationTimeChange(Sender: TObject);
    procedure chkLastAccessTimeChange(Sender: TObject);
    procedure chkLastWriteTimeChange(Sender: TObject);
    procedure edtOctalKeyPress(Sender: TObject; var Key: char);
    procedure edtOctalKeyUp(Sender: TObject; var {%H-}Key: Word; {%H-}Shift: TShiftState);
    procedure FormCreate(Sender: TObject);
    procedure ZVCreationDateTimeChange(Sender: TObject);
    procedure ZVLastAccessDateTimeChange(Sender: TObject);
    procedure ZVLastWriteDateTimeChange(Sender: TObject);
    procedure ZVCreationDateTimeClick(Sender: TObject);
    procedure ZVLastWriteDateTimeClick(Sender: TObject);
    procedure ZVLastAccessDateTimeClick(Sender: TObject);
  private
    FOperation: TFileSourceSetFilePropertyOperation;
    FSetAttributesOptions: TCopyAttributesOptions;
    FSourceFrame: TFileView;
    FTargetFrame: TFileView;
    FChangeTriggersEnabled: Boolean;
    procedure ShowMode(Mode: TFileAttrs);
    procedure ShowAttr(Attr: TFileAttrs);
    procedure UpdateAllowGrayed(AllowGrayed: Boolean);
    function FormatUnixAttributesEx(iAttr: TFileAttrs): String;
    function GetModeFromForm(out ExcludeAttrs: TFileAttrs): TFileAttrs;
    function GetAttrFromForm(out ExcludeAttrs: TFileAttrs): TFileAttrs;

    function CreateNewProperties(const f: TFile): TFileProperties;
    procedure LoadProperties(const checked: Boolean);
  protected
    function DialogChar(var Message: TLMKey): Boolean; override;
  public
    constructor Create(
      const aOwner: TComponent;
      const aOperation: TFileSourceSetFilePropertyOperation;
      const aSourceFrame: TFileView;
      const aTargetFrame: TFileView ); reintroduce;
  end;

function ShowChangeFilePropertiesDialog(
  const aOperation: TFileSourceSetFilePropertyOperation;
  const aSourceFrame: TFileView;
  const aTargetFrame: TFileView ): Boolean;

resourcestring
  rsSetFilePropertiesLoadFromActivePanel = 'Active panel (source)';
  rsSetFilePropertiesLoadFromInactivePanel = 'Inactive panel (target)';
  rsSetFilePropertiesLoadFromClipboard = 'Clipboard';

implementation

{$R *.lfm}

uses
  LCLType, ImgList, EditBtn,
  uFileSource, uFileSystemFileSource, uFileSourceManager,
  DCFileAttributes, DCStrUtils, uDCUtils, uKeyboard, uClipboard,
  fSetFilePropertiesAdvLoad;

function ShowChangeFilePropertiesDialog(
  const aOperation: TFileSourceSetFilePropertyOperation;
  const aSourceFrame: TFileView;
  const aTargetFrame: TFileView ): Boolean;
begin
  with TfrmSetFileProperties.Create(Application, aOperation, aSourceFrame, aTargetFrame) do
  try
    Result:= (ShowModal = mrOK);
  finally
    Free;
  end;
end;

{ TfrmSetFileProperties }

procedure TfrmSetFileProperties.btnOKClick(Sender: TObject);
var
  theNewProperties: TFileProperties;
begin
  with FOperation do
  begin
    theNewProperties:= NewProperties;
    if fpAttributes in SupportedProperties then
      begin
        if theNewProperties[fpAttributes] is TNtfsFileAttributesProperty then
          IncludeAttributes:= GetAttrFromForm(ExcludeAttributes);
        if theNewProperties[fpAttributes] is TUnixFileAttributesProperty then
          IncludeAttributes:= GetModeFromForm(ExcludeAttributes);
        // Nothing changed, clear new property
        if (IncludeAttributes = 0) and (ExcludeAttributes = 0) then
        begin
          theNewProperties[fpAttributes].Free;
          theNewProperties[fpAttributes]:= nil;
        end;
      end;
    if chkCreationTime.Checked then
      (theNewProperties[fpCreationTime] as TFileCreationDateTimeProperty).Value:= ZVCreationDateTime.DateTime
    else
      begin
        theNewProperties[fpCreationTime].Free;
        theNewProperties[fpCreationTime]:= nil;
      end;
    if chkLastWriteTime.Checked then
      (theNewProperties[fpModificationTime] as TFileModificationDateTimeProperty).Value:= ZVLastWriteDateTime.DateTime
    else
      begin
        theNewProperties[fpModificationTime].Free;
        theNewProperties[fpModificationTime]:= nil;
      end;
    if chkLastAccessTime.Checked then
      (theNewProperties[fpLastAccessTime] as TFileLastAccessDateTimeProperty).Value:= ZVLastAccessDateTime.DateTime
    else
      begin
        theNewProperties[fpLastAccessTime].Free;
        theNewProperties[fpLastAccessTime]:= nil;
      end;
    NewProperties:= theNewProperties;
    Recursive:= chkRecursive.Checked;
  end;
end;

procedure TfrmSetFileProperties.cbChangeModeClick(Sender: TObject);
var
  AMode, ExcludeAttrs: TFileAttrs;
  CheckBox: TCheckBox absolute Sender;
begin
  if FChangeTriggersEnabled then
  begin
    FChangeTriggersEnabled := False;
    if CheckBox.State = cbGrayed then
    begin
      edtOctal.Text:= EmptyStr;
      lblAttrText.Caption:= EmptyStr;
    end
    else begin
      AMode:= GetModeFromForm(ExcludeAttrs);
      edtOctal.Text:= DecToOct(AMode);
      lblAttrText.Caption:= FormatUnixAttributesEx(AMode);
    end;
    FChangeTriggersEnabled := True;
  end;
end;

procedure TfrmSetFileProperties.chkChangeAttrClick(Sender: TObject);
begin
  // Called after checking any windows-check
end;

// on macOS, set Key to #0 in OnKeyPress doesn't prevent Key sending to TEdit
// because TEdit had handled the Event before calling OnKeyPress
procedure TfrmSetFileProperties.edtOctalKeyPress(Sender: TObject; var Key: char);
begin
  case Key of
    '0'..'7',
    Chr(VK_BACK),
    Chr(VK_DELETE),
    Chr(VK_ESCAPE),
    Chr(VK_RETURN): ;
    else
      Key:= #0;
  end;
end;

procedure TfrmSetFileProperties.edtOctalKeyUp(Sender: TObject; var Key: Word;
  Shift: TShiftState);
var
  AMode: TFileAttrs;
begin
  if FChangeTriggersEnabled then
  begin
    FChangeTriggersEnabled := False;
    try
      AMode:= OctToDec(edtOctal.Text);
      lblAttrText.Caption:= FormatUnixAttributesEx(AMode);
      ShowMode(AMode);
    except
      on e: EConvertError do;
    end;
    FChangeTriggersEnabled := True;
  end;
end;

procedure TfrmSetFileProperties.FormCreate(Sender: TObject);
var
  AGlyphs: TLCLGlyphs;
  AIndex: TImageIndex;
begin
  AGlyphs:= LCLGlyphs;
  AIndex:= AGlyphs.GetImageIndex(ResBtnTime);

  btnCreationTime.Images:= AGlyphs;
  btnLastWriteTime.Images:= AGlyphs;
  btnLastAccessTime.Images:= AGlyphs;
  btnCreationTime.ImageIndex:= AIndex;
  btnLastWriteTime.ImageIndex:= AIndex;
  btnLastAccessTime.ImageIndex:= AIndex;
end;

procedure TfrmSetFileProperties.ShowMode(Mode: TFileAttrs);
begin
  cbReadOwner.Checked:= ((Mode and S_IRUSR) = S_IRUSR);
  cbWriteOwner.Checked:= ((Mode and S_IWUSR) = S_IWUSR);
  cbExecOwner.Checked:= ((Mode and S_IXUSR) = S_IXUSR);

  cbReadGroup.Checked:= ((Mode and S_IRGRP) = S_IRGRP);
  cbWriteGroup.Checked:= ((Mode and S_IWGRP) = S_IWGRP);
  cbExecGroup.Checked:= ((Mode and S_IXGRP) = S_IXGRP);

  cbReadOther.Checked:= ((Mode and S_IROTH) = S_IROTH);
  cbWriteOther.Checked:= ((Mode and S_IWOTH) = S_IWOTH);
  cbExecOther.Checked:= ((Mode and S_IXOTH) = S_IXOTH);

  cbSuid.Checked:= ((Mode and S_ISUID) = S_ISUID);
  cbSgid.Checked:= ((Mode and S_ISGID) = S_ISGID);
  cbSticky.Checked:= ((Mode and S_ISVTX) = S_ISVTX);
end;

procedure TfrmSetFileProperties.ShowAttr(Attr: TFileAttrs);
begin
  chkArchive.Checked:= ((Attr and FILE_ATTRIBUTE_ARCHIVE) <> 0);
  chkReadOnly.Checked:= ((Attr and FILE_ATTRIBUTE_READONLY) <> 0);
  chkHidden.Checked:= ((Attr and FILE_ATTRIBUTE_HIDDEN) <> 0);
  chkSystem.Checked:= ((Attr and FILE_ATTRIBUTE_SYSTEM) <> 0);
end;

procedure TfrmSetFileProperties.UpdateAllowGrayed(AllowGrayed: Boolean);
var
  Index: Integer;
begin
  lblAttrInfo.Visible:= AllowGrayed;
  for Index:= 0 to gbWinAttributes.ControlCount - 1 do
  begin
    if gbWinAttributes.Controls[Index] is TCheckBox then
      TCheckBox(gbWinAttributes.Controls[Index]).AllowGrayed:= AllowGrayed;
  end;
  lblModeInfo.Visible:= AllowGrayed;
  for Index:= 0 to gbUnixAttributes.ControlCount - 1 do
  begin
    if gbUnixAttributes.Controls[Index] is TCheckBox then
      TCheckBox(gbUnixAttributes.Controls[Index]).AllowGrayed:= AllowGrayed;
  end;
end;

function TfrmSetFileProperties.FormatUnixAttributesEx(iAttr: TFileAttrs): String;
begin
  Result:= Copy(FormatUnixAttributes(iAttr), 2, MaxInt);
end;

function TfrmSetFileProperties.GetModeFromForm(out ExcludeAttrs: TFileAttrs): TFileAttrs;
begin
  Result:= 0;
  ExcludeAttrs:= 0;
  case cbReadOwner.State of
    cbChecked:  Result:= (Result or S_IRUSR);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or S_IRUSR;
  end;
  case cbWriteOwner.State of
    cbChecked: Result:= (Result or S_IWUSR);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or S_IWUSR;
  end;
  case cbExecOwner.State of
    cbChecked: Result:= (Result or S_IXUSR);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or S_IXUSR;
  end;
  case cbReadGroup.State of
    cbChecked: Result:= (Result or S_IRGRP);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or S_IRGRP;
  end;
  case cbWriteGroup.State of
    cbChecked: Result:= (Result or S_IWGRP);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or S_IWGRP;
  end;
  case cbExecGroup.State of
    cbChecked: Result:= (Result or S_IXGRP);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or S_IXGRP;
  end;
  case cbReadOther.State of
    cbChecked: Result:= (Result or S_IROTH);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or S_IROTH;
  end;
  case cbWriteOther.State of
    cbChecked: Result:= (Result or S_IWOTH);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or S_IWOTH;
  end;
  case cbExecOther.State of
    cbChecked: Result:= (Result or S_IXOTH);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or S_IXOTH;
  end;

  case cbSuid.State of
    cbChecked: Result:= (Result or S_ISUID);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or S_ISUID;
  end;
  case cbSgid.State of
    cbChecked: Result:= (Result or S_ISGID);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or S_ISGID;
  end;
  case cbSticky.State of
    cbChecked: Result:= (Result or S_ISVTX);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or S_ISVTX;
  end;
end;

function TfrmSetFileProperties.GetAttrFromForm(out ExcludeAttrs: TFileAttrs): TFileAttrs;
begin
  Result:= 0;
  ExcludeAttrs:= 0;
  case chkArchive.State of
    cbChecked: Result:= (Result or FILE_ATTRIBUTE_ARCHIVE);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or FILE_ATTRIBUTE_ARCHIVE;
  end;
  case chkReadOnly.State of
    cbChecked: Result:= (Result or FILE_ATTRIBUTE_READONLY);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or FILE_ATTRIBUTE_READONLY;
  end;
  case chkHidden.State of
    cbChecked: Result:= (Result or FILE_ATTRIBUTE_HIDDEN);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or FILE_ATTRIBUTE_HIDDEN;
  end;
  case chkSystem.State of
    cbChecked: Result:= (Result or FILE_ATTRIBUTE_SYSTEM);
    cbUnchecked: ExcludeAttrs:= ExcludeAttrs or FILE_ATTRIBUTE_SYSTEM;
  end;
end;

procedure TfrmSetFileProperties.LoadProperties(const checked: Boolean);
  procedure loadAttributes;
  begin
    if NOT (fpAttributes in FOperation.SupportedProperties) then
      Exit;
    UpdateAllowGrayed((FOperation.TargetFiles.Count > 1) or FOperation.TargetFiles[0].IsDirectory);
    if FOperation.NewProperties[fpAttributes] is TNtfsFileAttributesProperty then
    begin
      if FOperation.TargetFiles.Count = 1 then
        ShowAttr((FOperation.NewProperties[fpAttributes] as TNtfsFileAttributesProperty).Value);
      gbWinAttributes.Show;
    end;
    if FOperation.NewProperties[fpAttributes] is TUnixFileAttributesProperty then
    begin
      if FOperation.TargetFiles.Count = 1 then
        ShowMode((FOperation.NewProperties[fpAttributes] as TUnixFileAttributesProperty).Value);
      gbUnixAttributes.Show;
    end;
  end;

  procedure loadDateTime;
  begin
    if (fpCreationTime in FOperation.SupportedProperties) and Assigned(FOperation.NewProperties[fpCreationTime]) then
    begin
      ZVCreationDateTime.DateTime:= (FOperation.NewProperties[fpCreationTime] as TFileCreationDateTimeProperty).Value;
      ZVCreationDateTime.Enabled:= True;
      chkCreationTime.Enabled:= True;
      btnCreationTime.Enabled:= True;
    end;
    if (fpModificationTime in FOperation.SupportedProperties) and Assigned(FOperation.NewProperties[fpModificationTime]) then
    begin
      ZVLastWriteDateTime.DateTime:= (FOperation.NewProperties[fpModificationTime] as TFileModificationDateTimeProperty).Value;
      ZVLastWriteDateTime.Enabled:= True;
      chkLastWriteTime.Enabled:= True;
      btnLastWriteTime.Enabled:= True;
    end;
    if (fpLastAccessTime in FOperation.SupportedProperties) and Assigned(FOperation.NewProperties[fpLastAccessTime]) then
    begin
      ZVLastAccessDateTime.DateTime:= (FOperation.NewProperties[fpLastAccessTime] as TFileLastAccessDateTimeProperty).Value;
      ZVLastAccessDateTime.Enabled:= True;
      chkLastAccessTime.Enabled:= True;
      btnLastAccessTime.Enabled:= True;
    end;
  end;

var
  lastActiveControl1: TWinControl;
begin
  if caoCopyAttributes in FSetAttributesOptions then
    loadAttributes;

  if caoCopyTime in FSetAttributesOptions then
    loadDateTime;

  if (checked=False) or (caoCopyTime in FSetAttributesOptions) then begin
    lastActiveControl1:= self.ActiveControl;
    if chkCreationTime.Enabled then chkCreationTime.Checked:= checked;
    if chkLastWriteTime.Enabled then chkLastWriteTime.Checked:= checked;
    if chkLastAccessTime.Enabled then chkLastAccessTime.Checked:= checked;
    self.ActiveControl:= lastActiveControl1;
  end;
end;

function TfrmSetFileProperties.DialogChar(var Message: TLMKey): Boolean;
begin
  if (ActiveControl is TDateTimePicker) and (GetKeyShiftState * [ssAlt] = []) then
  begin
    Message.Result:= 0;
    Exit(True);
  end;
  inherited DialogChar(Message);
end;

function TfrmSetFileProperties.CreateNewProperties(const f: TFile): TFileProperties;
var
  aFileProperties: TFileProperties;
begin
  FillByte(aFileProperties, SizeOf(aFileProperties), 0);
  if fpAttributes in f.SupportedProperties then
    aFileProperties[fpAttributes]:= f.Properties[fpAttributes].Clone;
  if fpModificationTime in f.SupportedProperties then
    aFileProperties[fpModificationTime]:= f.Properties[fpModificationTime].Clone;
  if fpCreationTime in f.SupportedProperties then
    aFileProperties[fpCreationTime]:= f.Properties[fpCreationTime].Clone;
  if fpLastAccessTime in f.SupportedProperties then
    aFileProperties[fpLastAccessTime]:= f.Properties[fpLastAccessTime].Clone;
  Result:= aFileProperties;
end;

constructor TfrmSetFileProperties.Create(
  const aOwner: TComponent;
  const aOperation: TFileSourceSetFilePropertyOperation;
  const aSourceFrame: TFileView;
  const aTargetFrame: TFileView );
begin
  inherited Create(aOwner);
  FOperation:= aOperation;
  FSetAttributesOptions:= [caoCopyTime, caoCopyAttributes];
  FSourceFrame:= aSourceFrame;
  FTargetFrame:= aTargetFrame;
  FChangeTriggersEnabled:= True;
  ZVCreationDateTime.DateTime:= NullDate;
  ZVLastWriteDateTime.DateTime:= NullDate;
  ZVLastAccessDateTime.DateTime:= NullDate;
  self.LoadProperties(False);
end;

procedure TfrmSetFileProperties.btnCreationTimeClick(Sender: TObject);
begin
  ZVCreationDateTime.DateTime:= Now;
  if not chkCreationTime.Checked then chkCreationTime.Checked:=TRUE;
  if ssCtrl in GetKeyShiftStateEx then SetOtherDateLikeThis(ZVCreationDateTime);
end;

procedure TfrmSetFileProperties.btnLastWriteTimeClick(Sender: TObject);
begin
  ZVLastWriteDateTime.DateTime:= Now;
  if not chkLastWriteTime.Checked then chkLastWriteTime.Checked:=TRUE;
  if ssCtrl in GetKeyShiftStateEx then SetOtherDateLikeThis(ZVLastWriteDateTime);
end;

procedure TfrmSetFileProperties.btnLoadAdvClick(Sender: TObject);
var
  dialog: TfrmSetFilePropertiesAdvLoad;
  ret: Integer;

  procedure initDialog;
  var
    captions: TStringArray;
    filenames: TStringArray;
    i: Integer;
  begin
    captions:= [rsSetFilePropertiesLoadFromActivePanel,
                rsSetFilePropertiesLoadFromInactivePanel,
                rsSetFilePropertiesLoadFromClipboard];
    filenames:= [FSourceFrame.GetActiveFileName,
                 FTargetFrame.GetActiveFileName,
                 GetFirstFilenameInClipboard];
    for i:= Low(captions) to High(captions) do begin
      if filenames[i] <> EmptyStr then
        dialog.rgLoadFrom.Items[i]:= captions[i] + ': ' + filenames[i]
      else
        dialog.rgLoadFrom.Items[i]:= captions[i];
      dialog.rgLoadFrom.Buttons[i].Enabled:= filenames[i] <> EmptyStr;
    end;

    dialog.frmProperties.chkTime.Checked:= caoCopyTime in FSetAttributesOptions;
    dialog.frmProperties.chkAttributes.Checked:= caoCopyAttributes in FSetAttributesOptions
  end;

  procedure doAdvancedAction;
  begin
    FSetAttributesOptions:= [];
    if dialog.frmProperties.chkTime.Checked then
      Include(FSetAttributesOptions, caoCopyTime);
    if dialog.frmProperties.chkAttributes.Checked then
      Include(FSetAttributesOptions, caoCopyAttributes);

    case dialog.rgLoadFrom.ItemIndex of
      0: self.btnLoadFromSourceClick(nil);
      1: self.btnLoadFromTargetClick(nil);
      2: self.btnLoadFromClipboardClick(nil);
    end;
  end;

begin
  dialog:= TfrmSetFilePropertiesAdvLoad.Create(nil);
  initDialog;
  ret:= dialog.ShowModal;
  if ret = mrOK then
    doAdvancedAction;
  dialog.Free;
end;

procedure TfrmSetFileProperties.btnLoadFromClipboardClick(Sender: TObject);
var
  path: String;
  f: TFile;
  fs: IFileSource;
begin
  path:= GetFirstFilenameInClipboard;
  if path = EmptyStr then
    Exit;

  f:= TFile.Create(EmptyStr);
  f.FullPath:= path;
  fs:= FileSourceManager.Find(TFileSystemFileSource, EmptyStr);
  fs.RetrieveProperties(f, [fpAttributes,fpModificationTime,fpCreationTime,fpLastAccessTime,fpChangeTime], []);
  FOperation.NewProperties:= self.CreateNewProperties(f);
  self.LoadProperties(True);
  f.Free;
end;

procedure TfrmSetFileProperties.btnLoadFromSourceClick(Sender: TObject);
var
  f: TFile;
begin
  f:= FSourceFrame.CloneActiveFile;
  if f = nil then
    Exit;
  FOperation.NewProperties:= self.CreateNewProperties(f);
  self.LoadProperties(True);
  f.Free;
end;

procedure TfrmSetFileProperties.btnLoadFromTargetClick(Sender: TObject);
var
  f: TFile;
begin
  f:= FTargetFrame.CloneActiveFile;
  if f = nil then
    Exit;
  FOperation.NewProperties:= self.CreateNewProperties(f);
  self.LoadProperties(True);
  f.Free;
end;

procedure TfrmSetFileProperties.btnLastAccessTimeClick(Sender: TObject);
begin
  ZVLastAccessDateTime.DateTime:= Now;
  if not chkLastAccessTime.Checked then chkLastAccessTime.Checked:=TRUE;
  if ssCtrl in GetKeyShiftStateEx then SetOtherDateLikeThis(ZVLastAccessDateTime);
end;

procedure TfrmSetFileProperties.SetOtherDateLikeThis(ReferenceZVDateTimePicker:TDateTimePicker);
begin
  if ReferenceZVDateTimePicker<>ZVCreationDateTime then
  begin
    ZVCreationDateTime.DateTime:=ReferenceZVDateTimePicker.DateTime;
    chkCreationTime.Checked:=TRUE;
  end;

  if ReferenceZVDateTimePicker<>ZVLastWriteDateTime then
  begin
    ZVLastWriteDateTime.DateTime:=ReferenceZVDateTimePicker.DateTime;
    chkLastWriteTime.Checked:=TRUE;
  end;

  if ReferenceZVDateTimePicker<>ZVLastAccessDateTime then
  begin
    ZVLastAccessDateTime.DateTime:=ReferenceZVDateTimePicker.DateTime;
    chkLastAccessTime.Checked:=TRUE;
   end;

  ReferenceZVDateTimePicker.SetFocus;
end;

procedure TfrmSetFileProperties.chkCreationTimeChange(Sender: TObject);
begin
  UpdateColor(ZVCreationDateTime, chkCreationTime.Checked);
  if (chkCreationTime.Checked and Visible) then ZVCreationDateTime.SetFocus;
end;

procedure TfrmSetFileProperties.chkLastAccessTimeChange(Sender: TObject);
begin
  UpdateColor(ZVLastAccessDateTime, chkLastAccessTime.Checked);
  if (chkLastAccessTime.Checked and Visible) then ZVLastAccessDateTime.SetFocus;
end;

procedure TfrmSetFileProperties.chkLastWriteTimeChange(Sender: TObject);
begin
  UpdateColor(ZVLastWriteDateTime, chkLastWriteTime.Checked);
  if (chkLastWriteTime.Checked and Visible) then ZVLastWriteDateTime.SetFocus;
end;

procedure TfrmSetFileProperties.ZVCreationDateTimeChange(Sender: TObject);
begin
  chkCreationTime.Checked:=True;
end;

procedure TfrmSetFileProperties.ZVLastAccessDateTimeChange(Sender: TObject);
begin
  chkLastAccessTime.Checked:=True;
end;

procedure TfrmSetFileProperties.ZVLastWriteDateTimeChange(Sender: TObject);
begin
  chkLastWriteTime.Checked:=True;
end;

procedure TfrmSetFileProperties.ZVCreationDateTimeClick(Sender: TObject);
begin
  if ssCtrl in GetKeyShiftStateEx then SetOtherDateLikeThis(ZVCreationDateTime);
end;

procedure TfrmSetFileProperties.ZVLastWriteDateTimeClick(Sender: TObject);
begin
  if ssCtrl in GetKeyShiftStateEx then SetOtherDateLikeThis(ZVLastWriteDateTime);
end;

procedure TfrmSetFileProperties.ZVLastAccessDateTimeClick(Sender: TObject);
begin
  if ssCtrl in GetKeyShiftStateEx then SetOtherDateLikeThis(ZVLastAccessDateTime);
end;

end.

