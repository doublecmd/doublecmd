{
   Double Commander
   -------------------------------------------------------------------------
   This unit contains TFileViewPage and TFileViewNotebook objects.

   Copyright (C) 2016-2024 Alexander Koblov (alexx2000@mail.ru)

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

   Notes:
   1. TFileViewNotebook.DestroyAllPages is the workaround for the bug of Lazarus.
      TFileViewNotebook.DestroyAllPages and the related codes can be removed,
      after Double Commander built with Lazarus 2.4 on Linux.
      see also:
      https://gitlab.com/freepascal.org/lazarus/lazarus/-/issues/40019
      https://github.com/doublecmd/doublecmd/pull/703
}

unit uFileViewNotebook; 

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Controls, ComCtrls, LMessages,
  LCLType, Forms,
  uFileView, uFilePanelSelect, DCXmlConfig, VTEmuCtl, VTEmuPty;

type

  TTabLockState = (
    tlsNormal,           //<en Default state.
    tlsPathLocked,       //<en Path changes are not allowed.
    tlsPathResets,       //<en Path is reset when activating the tab.
    tlsDirsInNewTab);    //<en Path change opens a new tab.

  TFileViewNotebook = class;

  { TFileViewPage }

  TFileViewPage = class(TTabSheet)
  private
    FLockState: TTabLockState;
    FLockPath: String;          //<en Path on which tab is locked
    FOnActivate: TNotifyEvent;
    FCurrentTitle: String;
    FPermanentTitle: String;
    FBackupViewMode: String;
    FBackupColumnSet: String;
    FOnChangeFileView: TNotifyEvent;
    FBackupViewClass: TFileViewClass;
    FTerminal: TVirtualTerminal;
    FPtyDevice: TCustomPtyDevice;
    FTermInitialized: Boolean;
    FTermNeedInit: Boolean;
    FTermSyncMode: Integer;
    FTermSyncDir: Integer;

    procedure AssignPage(OtherPage: TFileViewPage);
    procedure AssignProperties(OtherPage: TFileViewPage);
    {en
       Retrieves the file view on this page.
    }
    function GetFileView: TFileView;
    {en
       Retrieves notebook on which this page is.
    }
    function GetNotebook: TFileViewNotebook;
    {en
       Frees current file view and assigns a new one.
    }
    procedure SetFileView(aFileView: TFileView);
    procedure SetLockState(NewLockState: TTabLockState);
    procedure SetPermanentTitle(AValue: String);

    procedure DoActivate;

  protected
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    procedure PaintWindow(DC: HDC); override;
{$IF DEFINED(LCLWIN32)}
    procedure RealSetText(const AValue: TCaption); override;
{$ENDIF}
    procedure WMEraseBkgnd(var Message: TLMEraseBkgnd); message LM_ERASEBKGND;

  public
    constructor Create(TheOwner: TComponent); override;
    destructor Destroy; override;

    function IsActive: Boolean;
    procedure MakeActive;
    procedure UpdateTitle;

    procedure LoadConfiguration(AConfig: TXmlConfig; ANode: TXmlNode);
    procedure SaveConfiguration(AConfig: TXmlConfig; ANode: TXmlNode);

    property LockState: TTabLockState read FLockState write SetLockState;
    property LockPath: String read FLockPath write FLockPath;
    property FileView: TFileView read GetFileView write SetFileView;
    property Notebook: TFileViewNotebook read GetNotebook;
    property PermanentTitle: String read FPermanentTitle write SetPermanentTitle;
    property CurrentTitle: String read FCurrentTitle;
    property OnActivate: TNotifyEvent read FOnActivate write FOnActivate;
    property BackupViewMode: String read FBackupViewMode write FBackupViewMode;
    property BackupColumnSet: String read FBackupColumnSet write FBackupColumnSet;
    property BackupViewClass: TFileViewClass read FBackupViewClass write FBackupViewClass;
    property OnChangeFileView: TNotifyEvent read FOnChangeFileView write FOnChangeFileView;
    property Terminal: TVirtualTerminal read FTerminal write FTerminal;
    property PtyDevice: TCustomPtyDevice read FPtyDevice write FPtyDevice;
    property TermInitialized: Boolean read FTermInitialized write FTermInitialized;
    property TermNeedInit: Boolean read FTermNeedInit write FTermNeedInit;
    property TermSyncMode: Integer read FTermSyncMode write FTermSyncMode;
    property TermSyncDir: Integer read FTermSyncDir write FTermSyncDir;
  end;

  { TFileViewNotebook }

  TFileViewNotebook = class(TPageControl)
  protected
    FFileViewInMainThread: TFileView;
    FNewPageResultInMainThread: TFileViewPage;
    procedure doNewPageInMainThread;

  private
    FNotebookSide: TFilePanelSelect;
    FStartDrag: Boolean;
    FDraggedPageIndex: Integer;
    FTabDblClicked: Boolean;
    FHintPageIndex: Integer;
    FHintPos: TPoint;
    FLastMouseDownTime: TDateTime;
    FLastMouseDownPageIndex: Integer;
    FOnTabsChanged: TNotifyEvent;

    function GetActivePage: TFileViewPage;
    function GetActiveView: TFileView;
    function GetFileViewOnPage(Index: Integer): TFileView;
    function GetPage(Index: Integer): TFileViewPage; reintroduce;

    procedure TabShowHint(Sender: TObject; HintInfo: PHintInfo);

  protected
    procedure DoChange; override;
    function GetPageClass: TCustomPageClass; override;
    procedure MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure MouseMove(Shift: TShiftState; X, Y: Integer); override;
    procedure MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer); override;
    procedure WMEraseBkgnd(var Message: TLMEraseBkgnd); message LM_ERASEBKGND;

{$IF (DEFINED(LCLQT) or DEFINED(LCLQT5) or DEFINED(LCLQT6))}
    procedure CNNotify(var Message: TLMNotify); message CN_NOTIFY;
{$ENDIF}

{$IF DEFINED(LCLWIN32)}
    procedure PaintWindow(DC: HDC); override;
{$ENDIF}

  public
    constructor Create(ParentControl: TWinControl;
                       NotebookSide: TFilePanelSelect); reintroduce;
{$IFDEF LCLWIN32}
    {en
       Removes the rectangle of the pages contents from erasing background to reduce flickering.
       This is not needed on non-Windows because EraseBackground is not used there.
    }
    procedure EraseBackground(DC: HDC); override;
    procedure WndProc(var Message: TLMessage); override;
{$ENDIF}
    function AddPage: TFileViewPage;
    function InsertPage(Index: Integer): TFileViewPage; reintroduce;
    function NewEmptyPage: TFileViewPage;
    function NewPage(CloneFromPage: TFileViewPage): TFileViewPage;
    function NewPage(CloneFromView: TFileView): TFileViewPage;
    function NewPageInMainThread(CloneFromView: TFileView): TFileViewPage;
    procedure RemovePage(Index: Integer); reintroduce;
    procedure RemovePage(var aPage: TFileViewPage);
    procedure DestroyAllPages;
    procedure ActivatePrevTab;
    procedure ActivateNextTab;
    procedure ActivateTabByIndex(Index: Integer);
    function IndexOfPageAt(P: TPoint): Integer; override;

    {en
       Returns @true if folder tabs are shown as a vertical list
       beside the notebook instead of the native tab header.
    }
    function IsVerticalTabs: Boolean;
    {en
       Returns @true if the tabs (native header or vertical list) should be visible.
    }
    function TabsVisible: Boolean;
    procedure UpdateTabsVisibility;
    {en
       Notifies listeners (vertical tab list) that pages, their titles
       or the active page have changed.
    }
    procedure TabsChanged;
    function GetTabHint(Index: Integer): String;
    {en
       Emulates double click on the tab with the given index (-1 = empty area).
    }
    procedure DoTabDblClick(Index: Integer);
    {en
       Moves page within this notebook or clones it from another notebook
       (removing it from the source when Shift is pressed).
    }
    procedure MovePageFrom(SourceNotebook: TFileViewNotebook; SourceIndex, TargetIndex: Integer);

    procedure DragDrop(Source: TObject; X,Y: Integer); override;
    procedure DragOver(Source: TObject; X,Y: Integer; State: TDragState;
                       var Accept: Boolean); override;

    property ActivePage: TFileViewPage read GetActivePage;
    property ActiveView: TFileView read GetActiveView;
    property DoubleClickPageIndex: Integer read FLastMouseDownPageIndex;
    property Page[Index: Integer]: TFileViewPage read GetPage;
    property View[Index: Integer]: TFileView read GetFileViewOnPage; default;
    property Side: TFilePanelSelect read FNotebookSide;
    property OnTabsChanged: TNotifyEvent read FOnTabsChanged write FOnTabsChanged;

  published
    property OnDblClick;
    property OnChange;
    property OnMouseDown;
    property OnMouseUp;
  end;

implementation

uses
  LCLIntf,
  LazUTF8,
  uGlobs,
  uColumnsFileView,
  uFileSource
  {$IF DEFINED(LCLGTK2)}
  , Glib2, Gtk2
  {$ELSEIF DEFINED(LCLWIN32)}
  , Win32Proc, Win32Themes, UxTheme, Graphics
  , Themes {$IF DEFINED(DARKWIN)}, uDarkStyle {$ENDIF}
  {$ENDIF}
  {$IF DEFINED(MSWINDOWS)}
  , Windows, Messages
  , uArchiveFileSource
  {$ENDIF}
  ;

// -- TFileViewPage -----------------------------------------------------------

procedure TFileViewPage.AssignPage(OtherPage: TFileViewPage);
begin
  AssignProperties(OtherPage);
  SetFileView(nil); // Remove previous view.
  OtherPage.FileView.Clone(Self);
end;

procedure TFileViewPage.AssignProperties(OtherPage: TFileViewPage);
begin
  FLockState      := OtherPage.FLockState;
  FLockPath       := OtherPage.FLockPath;
  FCurrentTitle   := OtherPage.FCurrentTitle;
  FPermanentTitle := OtherPage.FPermanentTitle;
end;

constructor TFileViewPage.Create(TheOwner: TComponent);
begin
  FLockState := tlsNormal;
  FBackupViewClass := TColumnsFileView;
  FTermSyncMode := 0;
  FTermSyncDir := 1;
  inherited Create(TheOwner);
end;

destructor TFileViewPage.Destroy;
begin
  // Terminal and PtyDevice may already be freed if their parent panel was
  // destroyed before us (the Notification override nils the references).
  if Assigned(FPtyDevice) then
  begin
    FPtyDevice.RemoveFreeNotification(Self);
    FreeAndNil(FPtyDevice);
  end;
  if Assigned(FTerminal) then
  begin
    FTerminal.RemoveFreeNotification(Self);
    FreeAndNil(FTerminal);
  end;
  inherited Destroy;
end;

procedure TFileViewPage.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited Notification(AComponent, Operation);
  if Operation = opRemove then
  begin
    if AComponent = FTerminal then
      FTerminal := nil
    else if AComponent = FPtyDevice then
      FPtyDevice := nil;
  end;
end;

{$IF DEFINED(LCLWIN32)}
procedure TFileViewPage.RealSetText(const AValue: TCaption);
begin
  inherited RealSetText(AValue);
  if HandleAllocated then
    LCLControlSizeNeedsUpdate(Parent, True);
end;
{$ENDIF}

function TFileViewPage.IsActive: Boolean;
begin
  Result := Assigned(Notebook) and (Notebook.PageIndex = PageIndex);
end;

procedure TFileViewPage.LoadConfiguration(AConfig: TXmlConfig; ANode: TXmlNode);
begin
  FLockState := TTabLockState(AConfig.GetValue(ANode, 'Options', Integer(tlsNormal)));
  FLockPath := AConfig.GetValue(ANode, 'LockPath', '');
  FPermanentTitle := AConfig.GetValue(ANode, 'Title', '');
end;

procedure TFileViewPage.SaveConfiguration(AConfig: TXmlConfig; ANode: TXmlNode);
begin
  AConfig.AddValueDef(ANode, 'Options', Integer(FLockState), Integer(tlsNormal));
  AConfig.AddValueDef(ANode, 'LockPath', FLockPath, '');
  AConfig.AddValueDef(ANode, 'Title', FPermanentTitle, '');
end;

procedure TFileViewPage.MakeActive;
var
  aFileView: TFileView;
begin
  if Assigned(Notebook) then
  begin
    Notebook.PageIndex := PageIndex;

    aFileView := FileView;
    if Assigned(aFileView) then
      aFileView.SetFocus;
  end;
end;

procedure TFileViewPage.PaintWindow(DC: HDC);
begin
  // Don't paint anything.
end;

procedure TFileViewPage.UpdateTitle;
  {$IFDEF MSWINDOWS}
  function LocalGetDriveName(A:string):string;
  begin
    result:=LowerCase(ExtractFileDrive(A));
    if length(result)>2 then // Server path name are shown simply like \: in TC so let's do the same for those who get used to that.
      result:='\:'
    else
      if Lowercase(A) = (result+DirectorySeparator) then
        result:=''; //To avoid to get "c:C:" :-)
  end;
 {$ENDIF}

var
  NewCaption: String;
begin
  if Assigned(FileView) then
  begin
    if FPermanentTitle <> '' then
    begin
      NewCaption := FPermanentTitle;
      FCurrentTitle := FPermanentTitle;
    end
    else
    begin
      NewCaption := FileView.FileSource.GetDescriber.tabCaption(FileView.FileSource, FileView.CurrentPath);
      FCurrentTitle := NewCaption;
    end;

    {$IFDEF MSWINDOWS}
    if tb_show_drive_letter in gDirTabOptions then
    begin
      if (FileView.FileSource is TArchiveFileSource) then
        with (FileView.FileSource as TArchiveFileSource) do NewCaption := LocalGetDriveName(ArchiveFileName) + NewCaption
      else
        NewCaption := LocalGetDriveName(FileView.CurrentPath) + NewCaption;
    end;
    {$ENDIF}

    if (FLockState in [tlsPathLocked, tlsPathResets, tlsDirsInNewTab]) and
       (tb_show_asterisk_for_locked in gDirTabOptions) then
      NewCaption := '*' + NewCaption;

    // Mark tabs whose current path is currently unavailable
    // (e.g. unplugged removable media or disconnected network share).
    if (not FileView.PathAvailable) and (tb_show_unavailable_marker in gDirTabOptions) then
      NewCaption := '?' + NewCaption;

    if (tb_text_length_limit in gDirTabOptions) and (UTF8Length(NewCaption) > gDirTabLimit) then
      NewCaption := UTF8Copy(NewCaption, 1, gDirTabLimit) + '..';

{$IF DEFINED(LCLGTK2)}
    Caption := NewCaption;
{$ELSE}
    Caption := StringReplace(NewCaption, '&', '&&', [rfReplaceAll]);
{$ENDIF}

    if Assigned(Notebook) then
      Notebook.TabsChanged;
  end;
end;

procedure TFileViewPage.WMEraseBkgnd(var Message: TLMEraseBkgnd);
begin
  Message.Result := 1;
end;

function TFileViewPage.GetFileView: TFileView;
begin
  if ComponentCount > 0 then
    Result := TFileView(Components[0])
  else
    Result := nil;
end;

procedure TFileViewPage.SetFileView(aFileView: TFileView);
var
  aComponent: TComponent;
begin
  if ComponentCount > 0 then
  begin
    aComponent := Components[0];
    aComponent.Free;
  end;

  if Assigned(aFileView) then
  begin
    aFileView.Parent := Self;
    BackupViewMode := EmptyStr;
    if Assigned(FOnChangeFileView) then
      FOnChangeFileView(aFileView);
  end;
end;

function TFileViewPage.GetNotebook: TFileViewNotebook;
begin
  Result := Parent as TFileViewNotebook;
end;

procedure TFileViewPage.SetLockState(NewLockState: TTabLockState);
begin
  if FLockState = NewLockState then Exit;
  if NewLockState in [tlsPathLocked, tlsPathResets, tlsDirsInNewTab] then
    begin
      LockPath := FileView.CurrentPath;
      if (FLockState <> tlsNormal) or (Length(FPermanentTitle) = 0) then
        FPermanentTitle := FileView.FileSource.GetDescriber.tabCaption(FileView.FileSource, LockPath);
    end
  else
    begin
      LockPath := '';
      if not (tb_keep_renamed_when_back_normal in gDirTabOptions) then
        FPermanentTitle := '';
    end;
  FLockState := NewLockState;
  UpdateTitle;
end;

procedure TFileViewPage.SetPermanentTitle(AValue: String);
begin
  if FPermanentTitle = AValue then Exit;
  FPermanentTitle := AValue;
  UpdateTitle;
end;

procedure TFileViewPage.DoActivate;
begin
  if Assigned(FOnActivate) then
    FOnActivate(Self);
end;

// -- TFileViewNotebook -------------------------------------------------------

constructor TFileViewNotebook.Create(ParentControl: TWinControl;
                                     NotebookSide: TFilePanelSelect);
begin
  inherited Create(ParentControl);
  ControlStyle := ControlStyle + [csNoFocus];

  Parent := ParentControl;
  TabStop := False;
  ShowHint := True;

  FHintPageIndex := -1;
  FNotebookSide := NotebookSide;
  FStartDrag := False;

  OnShowHint := @TabShowHint;

  {$IFDEF MSWINDOWS}
  // The pages contents are removed from drawing background in EraseBackground.
  // But double buffering could be enabled to eliminate flickering of drawing
  // the tabs buttons themselves. But currently there's a bug where the buffer
  // bitmap is temporarily drawn in different position, probably at (0,0) and
  // not where pages contents start (after applying TCM_ADJUSTRECT).
  //DoubleBuffered := True;
  {$ENDIF}
end;

function TFileViewNotebook.GetActivePage: TFileViewPage;
begin
  if PageIndex <> -1 then
    Result := GetPage(PageIndex)
  else
    Result := nil;
end;

function TFileViewNotebook.GetActiveView: TFileView;
var
  APage: TFileViewPage;
begin
  APage := GetActivePage;
  if Assigned(APage) then
    Result := APage.FileView
  else
    Result := nil;
end;

function TFileViewNotebook.GetFileViewOnPage(Index: Integer): TFileView;
var
  APage: TFileViewPage;
begin
  APage := GetPage(Index);
  Result := APage.FileView;
end;

function TFileViewNotebook.GetPage(Index: Integer): TFileViewPage;
begin
  Result := TFileViewPage(CustomPage(Index));
end;

function TFileViewNotebook.AddPage: TFileViewPage;
begin
  Result := InsertPage(PageCount);
end;

function TFileViewNotebook.InsertPage(Index: Integer): TFileViewPage;
begin
  Tabs.Insert(Index, '');
  Result := GetPage(Index);
  UpdateTabsVisibility;
  TabsChanged;
end;

function TFileViewNotebook.NewEmptyPage: TFileViewPage;
begin
  if tb_open_new_near_current in gDirTabOptions then
    Result := InsertPage(PageIndex + 1)
  else
    Result := InsertPage(PageCount);
end;

function TFileViewNotebook.NewPage(CloneFromPage: TFileViewPage): TFileViewPage;
begin
  if Assigned(CloneFromPage) then
  begin
    Result := NewEmptyPage;
    Result.AssignPage(CloneFromPage);
  end
  else
    Result := nil;
end;

function TFileViewNotebook.NewPage(CloneFromView: TFileView): TFileViewPage;
begin
  if Assigned(CloneFromView) then
  begin
    Result := NewEmptyPage;
    CloneFromView.Clone(Result);
  end
  else
    Result := nil;
end;

procedure TFileViewNotebook.doNewPageInMainThread;
begin
  FNewPageResultInMainThread:= self.NewPage(FFileViewInMainThread);
end;

function TFileViewNotebook.NewPageInMainThread(CloneFromView: TFileView): TFileViewPage;
begin
  FFileViewInMainThread:= CloneFromView;
  TThread.Synchronize(nil, @doNewPageInMainThread);
  Result:= FNewPageResultInMainThread;
  FFileViewInMainThread:= nil;
  FNewPageResultInMainThread:= nil;
end;

procedure TFileViewNotebook.RemovePage(Index: Integer);
begin
{$IFDEF LCLGTK2}
  // If removing currently active page, switch to another page first.
  // Otherwise there can be no page selected.
  if (PageIndex = Index) and (PageCount > 1) then
  begin
    if Index = PageCount - 1 then
      Page[Index - 1].MakeActive
    else
      Page[Index + 1].MakeActive;
  end;
{$ENDIF}

  Tabs.Delete(Index);

  UpdateTabsVisibility;

{$IFNDEF LCLGTK2}
  // Force-activate current page.
  if PageIndex <> -1 then
    Page[PageIndex].MakeActive;
{$ENDIF}

  TabsChanged;
end;

procedure TFileViewNotebook.RemovePage(var aPage: TFileViewPage);
begin
  RemovePage(aPage.PageIndex);
  aPage := nil;
end;

procedure TFileViewNotebook.WMEraseBkgnd(var Message: TLMEraseBkgnd);
begin
  inherited WMEraseBkgnd(Message);
  // Always set as handled otherwise if not handled Windows will draw background
  // with hbrBackground brush of the window class. This might cause flickering
  // because later background will be again be erased but with TControl.Brush.
  // This is not actually needed on non-Windows because WMEraseBkgnd is not used there.
  Message.Result := 1;
end;

{$IF (DEFINED(LCLQT) or DEFINED(LCLQT5) or DEFINED(LCLQT6))}
procedure TFileViewNotebook.CNNotify(var Message: TLMNotify);
begin
  // Workaround: https://github.com/doublecmd/doublecmd/issues/1570
  if Message.NMHdr^.code = TCN_SELCHANGE then
  begin
    if PtrInt(Message.NMHDR^.idfrom) >= PageCount then
      Message.NMHDR^.idfrom:= PtrUInt(PageCount - 1);
  end;
  inherited CNNotify(Message);
end;
{$ENDIF}

{$IF DEFINED(LCLWIN32)}
procedure TFileViewNotebook.PaintWindow(DC: HDC);
var
  ARect: TRect;
begin
  inherited PaintWindow(DC);
{$IF DEFINED(DARKWIN)}
  if g_darkModeEnabled then Exit;
{$ENDIF}
  if (Win32MajorVersion >= 10) and (PageIndex > -1) then
  begin
    ARect:= TabRect(PageIndex);
    IntersectClipRect(DC, ARect.Left, ARect.Top, ARect.Right, ARect.Top + ScaleY(3, 96));
    InflateRect(ARect, ScaleX(8, 96), 0);
    DrawThemeBackground(TWin32ThemeServices(ThemeServices).Theme[teToolBar], DC, TP_BUTTON, TS_CHECKED, ARect, nil);
  end;
end;
{$ENDIF}

procedure TFileViewNotebook.DestroyAllPages;
var
  i: Integer;
begin
  for i:=PageCount-1 downto 0 do
    if i<>ActivePageIndex then Tabs.Delete( i );
  Tabs.Delete( 0 );
  TabsChanged;
end;

procedure TFileViewNotebook.ActivatePrevTab;
begin
  if PageIndex = 0 then
    Page[PageCount - 1].MakeActive
  else
    Page[PageIndex - 1].MakeActive;
end;

procedure TFileViewNotebook.ActivateNextTab;
begin
  if PageIndex = PageCount - 1 then
    Page[0].MakeActive
  else
    Page[PageIndex + 1].MakeActive;
end;

procedure TFileViewNotebook.ActivateTabByIndex(Index: Integer);
begin
  if Index < -1 then
    Exit;
  if Index = -1 then
    Page[PageCount - 1].MakeActive
  else if PageCount >= Index + 1 then
    Page[Index].MakeActive;
end;

function TFileViewNotebook.IndexOfPageAt(P: TPoint): Integer;
begin
  Result:= inherited IndexOfPageAt(P);
  if (Result >= PageCount) then Result:= -1;
end;

function TFileViewNotebook.IsVerticalTabs: Boolean;
begin
  Result:= gDirTabPosition in [tbpos_left, tbpos_right, tbpos_middle, tbpos_sides];
end;

function TFileViewNotebook.TabsVisible: Boolean;
begin
  Result:= ((PageCount > 1) or (tb_always_visible in gDirTabOptions)) and gDirectoryTabs;
end;

procedure TFileViewNotebook.UpdateTabsVisibility;
begin
  // In vertical mode the tabs are shown by the separate tab list control
  ShowTabs:= TabsVisible and not IsVerticalTabs;
end;

procedure TFileViewNotebook.TabsChanged;
begin
  if Assigned(FOnTabsChanged) then
    FOnTabsChanged(Self);
end;

function TFileViewNotebook.GetTabHint(Index: Integer): String;
var
  AView: TFileView;
  fs: IFileSource;
begin
  Result:= EmptyStr;
  if (Index < 0) or (Index >= PageCount) then Exit;

  AView:= View[Index];
  if not Assigned(AView) then Exit;
  fs:= AView.FileSource;

  if (Index <> PageIndex) and (Length(Page[Index].LockPath) <> 0) then
    Result:= '* ' + fs.GetDescriber.tabHint(fs, Page[Index].LockPath)
  else
    Result:= fs.GetDescriber.tabHint(fs, AView.CurrentPath);
end;

procedure TFileViewNotebook.DoTabDblClick(Index: Integer);
begin
  if Assigned(OnDblClick) then
  begin
    FStartDrag:= False;
    FLastMouseDownTime:= 0;
    FLastMouseDownPageIndex:= Index;
    OnDblClick(Self);
    FLastMouseDownPageIndex:= -1;
  end;
end;

procedure TFileViewNotebook.MovePageFrom(SourceNotebook: TFileViewNotebook;
  SourceIndex, TargetIndex: Integer);
var
  ANewPage, DraggedPage: TFileViewPage;
begin
  if (SourceIndex < 0) or (SourceIndex >= SourceNotebook.PageCount) then
    Exit;

  if SourceNotebook = Self then
  begin
    // Move within the same panel.
    if (TargetIndex <> -1) and (TargetIndex <> SourceIndex) and (TargetIndex < PageCount) then
    begin
      Tabs.Move(SourceIndex, TargetIndex);
      TabsChanged;
    end;
  end
  else begin
    // Move page between panels.
    DraggedPage := SourceNotebook.Page[SourceIndex];

    if (TargetIndex < 0) or (TargetIndex > PageCount) then
      TargetIndex := PageCount;

    // Create a clone of the page in the panel.
    ANewPage := InsertPage(TargetIndex);
    ANewPage.AssignPage(DraggedPage);
    ANewPage.MakeActive;

    if (ssShift in GetKeyShiftState) and (SourceNotebook.PageCount > 1) then
    begin
      // Remove page from source panel.
      SourceNotebook.RemovePage(DraggedPage);
    end;
  end;
end;

// compared to handling hints in MouseMove(), DoShowHint() is compatible
// with all WidgetSets.
// on Windows, when Mouse Move in the blank of the TabControl,
// MouseMove() will not be called, then the wrong hint is shown.
procedure TFileViewNotebook.TabShowHint(Sender: TObject; HintInfo: PHintInfo);
var
  ATabIndex: Integer;
begin
  ATabIndex := IndexOfPageAt( ScreenToClient(Mouse.CursorPos) );

  if ATabIndex >= 0 then begin
    HintInfo^.HintStr := GetTabHint(ATabIndex);
  end else begin
    HintInfo^.HintStr := '';
    FHintPos := TPoint.Zero;
  end;

  if ATabIndex <> FHintPageIndex then begin
    FHintPageIndex := ATabIndex;
    FHintPos := HintInfo^.HintPos;
  end else begin
    if not FHintPos.IsZero then
      HintInfo^.HintPos := FHintPos;
  end;

  HintInfo^.ReshowTimeout := 500;
end;

procedure TFileViewNotebook.MouseDown(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
{$IF DEFINED(LCLGTK2)}
var
  ArrowWidth: Integer;
  arrow_spacing: gint = 0;
  scroll_arrow_hlength: gint = 16;
{$ENDIF}
begin
  inherited;

  if Button = mbLeft then
  begin
    FDraggedPageIndex := IndexOfPageAt(Classes.Point(X, Y));
    FStartDrag := (FDraggedPageIndex <> -1);
  end;
  // Emulate double click
  if (Button = mbLeft) and Assigned(OnDblClick) then
    begin
      if ((Now - FLastMouseDownTime) > ((1/86400)*(GetDoubleClickTime/1000))) then
        begin
          FLastMouseDownTime:= Now;
          FLastMouseDownPageIndex:= FDraggedPageIndex;
        end
      else if (FDraggedPageIndex = FLastMouseDownPageIndex) then
        begin
          {$IF DEFINED(LCLGTK2)}
          gtk_widget_style_get(PGtkWidget(Self.Handle),
                               'arrow-spacing', @arrow_spacing,
                               'scroll-arrow-hlength', @scroll_arrow_hlength,
                               nil);
          ArrowWidth:= arrow_spacing + scroll_arrow_hlength;
          if (X > ArrowWidth) and (X < ClientWidth - ArrowWidth) then
          {$ENDIF}

          {$IFNDEF LCLCOCOA}
          OnDblClick(Self);
          FStartDrag:= False;
          FLastMouseDownTime:= 0;
          FLastMouseDownPageIndex:= -1;
          {$ELSE}
          FStartDrag:= False;
          FLastMouseDownTime:= 0;
          FTabDblClicked := true;
          {$ENDIF}

        end;
    end;
end;

procedure TFileViewNotebook.MouseMove(Shift: TShiftState; X, Y: Integer);
begin
  inherited;
  if FStartDrag then
  begin
    FStartDrag := False;
    BeginDrag(False);
  end;
end;

procedure TFileViewNotebook.MouseUp(Button: TMouseButton; Shift: TShiftState; X, Y: Integer);
begin
{$IFDEF LCLCOCOA}
  if FTabDblClicked then
  begin
    OnDblClick(Self);
    FLastMouseDownPageIndex:= -1;
    FTabDblClicked := false;
  end;
{$ENDIF}

  inherited;

  FStartDrag := False;
end;

procedure TFileViewNotebook.DragOver(Source: TObject; X,Y: Integer; State: TDragState; var Accept: Boolean);
var
  ATabIndex: Integer;
begin
  if (Source is TFileViewNotebook) then
  begin
    ATabIndex := IndexOfPageAt(Classes.Point(X, Y));
    Accept := (Source <> Self) or
              ((ATabIndex <> -1) and (ATabIndex <> FDraggedPageIndex));
  end
  else begin
    inherited DragOver(Source, X, Y, State, Accept);
  end;
end;

{$IFDEF LCLWIN32}
procedure TFileViewNotebook.EraseBackground(DC: HDC);
var
  ARect: TRect;
  SaveIndex: Integer;
  Clip: Integer;
begin
  if HandleAllocated and (DC <> 0) then
  begin
    ARect := Classes.Rect(0, 0, Width, Height);
    Windows.TabCtrl_AdjustRect(Handle, False, ARect);
    SaveIndex := SaveDC(DC);
    Clip := ExcludeClipRect(DC, ARect.Left, ARect.Top, ARect.Right, ARect.Bottom);
    if Clip <> NullRegion then
    begin
      ARect := Classes.Rect(0, 0, Width, Height);
      FillRect(DC, ARect, HBRUSH(Brush.Reference.Handle));
    end;
    RestoreDC(DC, SaveIndex);
  end;
end;

procedure TFileViewNotebook.WndProc(var Message: TLMessage);
begin
  inherited WndProc(Message);
  if Message.Msg = TCM_ADJUSTRECT then
  begin
    if Message.WParam = 0 then
      PRect(Message.LParam)^.Left := PRect(Message.LParam)^.Left - 2
    else begin
      PRect(Message.LParam)^.Left := PRect(Message.LParam)^.Left + 2;
    end;
  end;
end;
{$ENDIF}

procedure TFileViewNotebook.DragDrop(Source: TObject; X,Y: Integer);
var
  SourceNotebook: TFileViewNotebook;
begin
  if (Source is TFileViewNotebook) then
  begin
    SourceNotebook := TFileViewNotebook(Source);
    MovePageFrom(SourceNotebook, SourceNotebook.FDraggedPageIndex,
                 IndexOfPageAt(Classes.Point(X, Y)));
  end
  else begin
    inherited DragDrop(Source, X, Y);
  end;
end;

procedure TFileViewNotebook.DoChange;
begin
  inherited DoChange;
  ActivePage.DoActivate;
{$IF DEFINED(LCLWIN32)}
  if (Win32MajorVersion >= 10)
  {$IF DEFINED(DARKWIN)} and (not g_darkModeEnabled){$ENDIF} then
    Invalidate;
{$ENDIF}
  TabsChanged;
end;

function TFileViewNotebook.GetPageClass: TCustomPageClass;
begin
  Result:= TFileViewPage;
end;

end.

