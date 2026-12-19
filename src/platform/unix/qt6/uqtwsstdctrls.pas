unit uQtWSStdCtrls;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils, StdCtrls, Controls, LCLType, QtWSStdCtrls,
  QtObjects, QtWidgets, Qt6;

type

  { TQtComboBoxHelper }

  TQtComboBoxHelper = class helper for TQtComboBox
  private
    procedure SlotCurrentRowChanged(AIndex: Integer); cdecl;
    function QObjectEventFilter(Sender: QObjectH; Event: QEventH): Boolean; cdecl;
  end;

  { TQtWSCustomComboBoxEx }

  TQtWSCustomComboBoxEx = class(TQtWSCustomComboBox)
  published
    class function  CreateHandle(const AWinControl: TWinControl;
      const AParams: TCreateParams): TLCLHandle; override;
    class procedure DestroyHandle(const AWinControl: TWinControl); override;
  end;

implementation

uses
  LazUTF16, WSLCLClasses, WSStdCtrls;

const
  HookKeyPress = 'DC_HookKeyPress';
  HookCurrentRowChanged = 'DC_HookCurrentRowChanged';

{ TQtComboBoxHelper }

procedure TQtComboBoxHelper.SlotCurrentRowChanged(AIndex: Integer); cdecl;
var
  AText: WideString;
begin
  if (AIndex >= 0) and (AIndex < DropList.ItemCount) then
  begin
    AText:= getItemText(AIndex);
    setText(AText);
    setSelection(0, UTF16Length(AText));
  end;
end;

function TQtComboBoxHelper.QObjectEventFilter(Sender: QObjectH; Event: QEventH): Boolean; cdecl;
var
  AKey: Integer;
begin
  if (QEvent_type(Event) = QEventKeyPress) then
  begin
    AKey:= QKeyEvent_key(QKeyEventH(Event));

    if (AKey = QtKey_Left) or (AKey = QtKey_Right) then
    begin
      setDroppedDown(False);
    end;
  end;
  Result:= False;
end;

{ TQtWSCustomComboBoxEx }

class function TQtWSCustomComboBoxEx.CreateHandle(
  const AWinControl: TWinControl; const AParams: TCreateParams): TLCLHandle;
var
  AHook: QListWidget_hookH;
  QEventHook: QObject_hookH;
  ComboBox: TQtComboBox absolute Result;
begin
  Result:= inherited CreateHandle(AWinControl, AParams);

  if Assigned(ComboBox) then
  begin
    QEventHook:= QObject_hook_create(QObjectH(ComboBox.DropList.Widget));
    QObject_hook_hook_events(QEventHook, @ComboBox.QObjectEventFilter);

    AHook:= QListWidget_hook_create(QObjectH(ComboBox.DropList.Widget));
    QListWidget_hook_hook_currentRowChanged(AHook, @ComboBox.SlotCurrentRowChanged);

    ComboBox.Props[HookKeyPress]:= QEventHook;
    ComboBox.Props[HookCurrentRowChanged]:= AHook;
  end;
end;

class procedure TQtWSCustomComboBoxEx.DestroyHandle(const AWinControl: TWinControl);
var
  ComboBox: TQtComboBox;
  AHook: QListWidget_hookH;
  QEventHook: QObject_hookH;
begin
  ComboBox:= TQtComboBox(AWinControl.Handle);

  QEventHook:= QObject_hookH(ComboBox.Props[HookKeyPress]);
  AHook:= QListWidget_hookH(ComboBox.Props[HookCurrentRowChanged]);

  if Assigned(QEventHook) then
  begin
    QObject_hook_destroy(QEventHook);
    ComboBox.Props[HookKeyPress]:= nil;
  end;

  if Assigned(AHook) then
  begin
    QListWidget_hook_destroy(AHook);
    ComboBox.Props[HookCurrentRowChanged]:= nil;
  end;

  inherited DestroyHandle(AWinControl);
end;

procedure Initialize;
begin
  WSStdCtrls.RegisterCustomComboBox;
  RegisterWSComponent(TCustomComboBox, TQtWSCustomComboBoxEx);
end;

initialization
  Initialize;

end.

