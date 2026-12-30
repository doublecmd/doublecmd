unit uDarwinPanel;

{$mode delphi}
{$modeswitch objectivec2}

interface

uses
  Classes, SysUtils,
  Controls, Forms, LCLType,
  CocoaAll, QuickLookUI, CocoaUtils, CocoaPrivate,
  uDarwinApplication, uDarwinFinderModel, uDarwinFinder;

type

  { TDarwinPanelUtil }

  TDarwinPanelUtil = class
  public
    class procedure showQuickLook;
    class procedure showEditFinderTags( const Sender: id; const control: TWinControl );
    class procedure showSharingService;
    class procedure showAirDrop;
  end;

  { TDarwinQLPanel }

  // the Quick Look panel, which follows the files of the active file panel
  TDarwinQLPanel = class
  private
    // the data source and the delegate of the panel, TQLPreviewPanelMate
    class var _mate: NSObject;
    // the file panel that gets the keys while the panel is shown
    class var _focusView: NSView;
    class var _keyHandlerInstalled: Boolean;
  private
    class procedure setFocusView( const responder: NSResponder );
    class procedure setItems( const urlArray: NSArray );
    class function handleEvent( const event: NSEvent ): Boolean;
    class procedure onApplicationKeyDown( Sender: TObject; var Key: Word; Shift: TShiftState );
  public
    // show the panel, or hide it if it is shown, like Space in Finder
    class procedure toggle;
    // show the current files of the active file panel in the shown panel
    class procedure update;
    // returns True if the panel was shown
    class function hide: Boolean;
    class function isVisible: Boolean;
  end;

implementation

type

  { TQLPreviewPanelMate }

  TQLPreviewPanelMate = objcclass( NSObject, QLPreviewPanelDataSourceProtocol, QLPreviewPanelDelegateProtocol )
  private
    _urlArray: NSArray;
  public
    function numberOfPreviewItemsInPreviewPanel (panel: QLPreviewPanel): NSInteger;
    function previewPanel_previewItemAtIndex (panel: QLPreviewPanel; index: NSInteger): QLPreviewItemProtocol;
    function previewPanel_handleEvent (panel: QLPreviewPanel; event: NSEvent): ObjCBOOL;
      message 'previewPanel:handleEvent:';
  public
    function initWithItems( urlArray: NSArray ): id; message 'setUrlArray:';
    procedure dealloc; override;
  end;

function TQLPreviewPanelMate.numberOfPreviewItemsInPreviewPanel(
  panel: QLPreviewPanel): NSInteger;
begin
  Result:= _urlArray.count;
end;

function TQLPreviewPanelMate.previewPanel_previewItemAtIndex(panel: QLPreviewPanel;
  index: NSInteger): QLPreviewItemProtocol;
begin
  Result:= QLPreviewItemProtocol( _urlArray.objectAtIndex(index) );
end;

function TQLPreviewPanelMate.previewPanel_handleEvent(panel: QLPreviewPanel;
  event: NSEvent): ObjCBOOL;
begin
  Result:= TDarwinQLPanel.handleEvent( event );
end;

function TQLPreviewPanelMate.initWithItems(urlArray: NSArray): id;
begin
  Result:= Inherited init;
  _urlArray:= urlArray;
  _urlArray.retain;
end;

procedure TQLPreviewPanelMate.dealloc;
begin
  _urlArray.release;
  Inherited;
end;

{ TDarwinQLPanel }

class procedure TDarwinQLPanel.setFocusView( const responder: NSResponder );
begin
  if Assigned(_focusView) then
    _focusView.release;
  _focusView:= nil;
  if Assigned(responder) and responder.isKindOfClass(NSView) then begin
    _focusView:= NSView(responder);
    _focusView.retain;
  end;
end;

class procedure TDarwinQLPanel.setItems( const urlArray: NSArray );
var
  panel: QLPreviewPanel;
  mate: TQLPreviewPanelMate;
begin
  panel:= QLPreviewPanel.sharedPreviewPanel;
  mate:= TQLPreviewPanelMate.alloc.initWithItems( urlArray );
  panel.setDataSource( mate );
  panel.setDelegate( mate );
  // the panel retains neither its data source nor its delegate
  if Assigned(_mate) then
    _mate.release;
  _mate:= mate;
end;

// The panel makes itself the key window when shown, and again when its content
// is loaded. Pass the keys on to the file panel, so its cursor keeps moving and
// the preview follows it. Escape is left to the panel to close it.
class function TDarwinQLPanel.handleEvent( const event: NSEvent ): Boolean;
const
  kVK_Escape = 53;
var
  callback: ICommonCallback;
begin
  Result:= False;
  if not ((event.type_ = NSKeyDown) or (event.type_ = NSKeyUp)) then
    Exit;
  if event.keyCode = kVK_Escape then
    Exit;
  if (_focusView = nil) or (_focusView.window = nil) then
    Exit;

  // the main window loses its first responder while the panel is shown,
  // restore it and make the main window key again, so that the file panel
  // counts as focused for the hotkeys (e.g. Tab) and the next keys go
  // directly to it
  _focusView.window.makeFirstResponder( _focusView );
  _focusView.window.makeKeyWindow;

  // LCL handles the keys in TCocoaApplication.sendEvent, before Cocoa does,
  // but the event was sent to the panel. Do the same for the file panel.
  callback:= _focusView.lclGetCallback;
  if Assigned(callback) then begin
    if callback.handleEventBeforeCocoa( event ) then
      _focusView.keyDown( event );
    callback.handleEventAfterCocoa( event );
  end;
  // the keys may move the focus, e.g. Tab to the other file panel
  if Assigned(_focusView.window) then
    setFocusView( _focusView.window.firstResponder );
  Result:= True;
end;

// The keys go to the file panel while the panel is shown,
// so Escape has to close the panel from there too.
class procedure TDarwinQLPanel.onApplicationKeyDown( Sender: TObject;
  var Key: Word; Shift: TShiftState );
begin
  if (Key = VK_ESCAPE) and (Shift = []) and hide then
    Key:= VK_UNKNOWN;
end;

class function TDarwinQLPanel.isVisible: Boolean;
begin
  Result:= Assigned(_mate) and
           QLPreviewPanel.sharedPreviewPanelExists and
           QLPreviewPanel.sharedPreviewPanel.isVisible;
end;

class procedure TDarwinQLPanel.toggle;
var
  lclArray: TStringArray;
begin
  if hide then
    Exit;

  lclArray:= TDCCocoaApplication(NSApp).serviceMenuGetFilenames;
  if lclArray = nil then
    Exit;

  if Assigned(NSApp.keyWindow) then
    setFocusView( NSApp.keyWindow.firstResponder )
  else
    setFocusView( nil );

  if not _keyHandlerInstalled then begin
    Application.AddOnKeyDownBeforeHandler( onApplicationKeyDown );
    _keyHandlerInstalled:= True;
  end;

  setItems( TCocoaCollectionUtil.urlArrayToNSArray(lclArray) );
  QLPreviewPanel.sharedPreviewPanel.makeKeyAndOrderFront( nil );
end;

class function TDarwinQLPanel.hide: Boolean;
begin
  Result:= isVisible;
  if Result then
    QLPreviewPanel.sharedPreviewPanel.orderOut( nil );
end;

class procedure TDarwinQLPanel.update;
var
  lclArray: TStringArray;
  urlArray: NSArray;
begin
  if not isVisible then
    Exit;

  lclArray:= TDCCocoaApplication(NSApp).serviceMenuGetFilenames;
  if lclArray = nil then
    Exit;

  urlArray:= TCocoaCollectionUtil.urlArrayToNSArray( lclArray );
  if urlArray.isEqualToArray( TQLPreviewPanelMate(_mate)._urlArray ) then
    Exit;

  setItems( urlArray );
  QLPreviewPanel.sharedPreviewPanel.reloadData;
end;

{ TDarwinPanelUtil }

class procedure TDarwinPanelUtil.showQuickLook;
begin
  TDarwinQLPanel.toggle;
end;

type

  { TFinderTagsEditorPanelHandler }

  TFinderTagsEditorPanelHandler = class
  private
    _urls: NSArray;
    _oldTagNames: NSArray;
  public
    constructor Create( const paths: TStringArray );
    destructor Destroy; override;
    procedure onClose( const cancel: Boolean; const newTagNames: NSArray );
  end;

constructor TFinderTagsEditorPanelHandler.Create( const paths: TStringArray );
begin
  _urls:= TCocoaCollectionUtil.urlArrayToNSArray( paths );
  _urls.retain;
  _oldTagNames:= TDarwinFinderModelUtil.getTagNamesOfFiles( _urls );
  _oldTagNames.retain;
end;

destructor TFinderTagsEditorPanelHandler.Destroy;
begin
  _oldTagNames.release;
  _urls.release;
end;

procedure TFinderTagsEditorPanelHandler.onClose( const cancel: Boolean; const newTagNames: NSArray );

  procedure processRemovedTags;
  var
    removedTagNames: NSMutableSet;
    tagName: NSString;
  begin
    removedTagNames:= NSMutableSet.setWithArray( _oldTagNames );
    removedTagNames.minusSet( NSSet.setWithArray(newTagNames) );
    for tagName in removedTagNames do begin
      TDarwinFinderModelUtil.removeTagForFiles( _urls, tagName );
    end;
  end;

  procedure processAddedTags;
  var
    addedTagNames: NSMutableSet;
    tagName: NSString;
  begin
    addedTagNames:= NSMutableSet.setWithArray( newTagNames );
    addedTagNames.minusSet( NSSet.setWithArray(_oldTagNames) );
    for tagName in addedTagNames do begin
      TDarwinFinderModelUtil.addTagForFiles( _urls, tagName );
    end;
  end;

begin
  if cancel then
    Exit;
  if newTagNames.isEqualToArray(_oldTagNames) then
    Exit;

  if _urls.count = 1 then begin
    TDarwinFinderModelUtil.setTagNamesOfFile( NSURL(_urls.objectAtIndex(0)), newTagNames );
  end else begin
    processRemovedTags;
    processAddedTags;
  end;
end;

class procedure TDarwinPanelUtil.showEditFinderTags(const Sender: id;
  const control: TWinControl);
var
  tagItem: NSToolBarItem absolute Sender;
  filenames: TStringArray;
  view: NSView;
  handler: TFinderTagsEditorPanelHandler;
begin
  filenames:= TDCCocoaApplication(NSApp).serviceMenuGetFilenames;
  if length(filenames) = 0 then
    Exit;

  view:= nil;
  if Assigned(tagItem) then
    view:= tagItem.valueForKey( NSSTR('_itemViewer') );
  if (view=nil) or (view.window=nil) then
    view:= NSView( control.Handle );

  handler:= TFinderTagsEditorPanelHandler.Create( filenames );
  TDarwinFinderUtil.popoverFileTagsEditor( filenames, handler.onClose, view , NSMaxYEdge );
end;

// Sharing Service
class procedure TDarwinPanelUtil.showSharingService;
var
  picker: NSSharingServicePicker;
  cocoaArray: NSArray;
  lclArray: TStringArray;
  point: TPoint;
  popupNSRect: NSRect;
  control: TWinControl;
begin
  if not TDCCocoaApplication(NSApp).serviceMenuIsReady then
    exit;

  lclArray:= TDCCocoaApplication(NSApp).serviceMenuGetFilenames;
  if lclArray = nil then
    Exit;

  cocoaArray:= TCocoaCollectionUtil.urlArrayToNSArray( lclArray );

  control:= Screen.ActiveControl;
  point:= control.ScreenToClient( Mouse.CursorPos );
  popupNSRect.origin.x:= point.X;
  popupNSRect.origin.y:= point.Y;
  popupNSRect.size:= NSMakeSize( 1, 1 );

  picker:= NSSharingServicePicker.alloc.initWithItems( cocoaArray );
  picker.showRelativeToRect_ofView_preferredEdge( popupNSRect, NSView(control.handle) , NSMaxXEdge );
  picker.release;
end;

class procedure TDarwinPanelUtil.showAirDrop;
var
  service: NSSharingService;
  lclArray: TStringArray;
  cocoaArray: NSArray;
begin
  lclArray:= TDCCocoaApplication(NSApp).serviceMenuGetFilenames;
  if lclArray = nil then
    Exit;

  cocoaArray:= TCocoaCollectionUtil.urlArrayToNSArray( lclArray );
  service:= NSSharingService.sharingServiceNamed( NSSharingServiceNameSendViaAirDrop );
  service.performWithItems( cocoaArray );
end;


end.

