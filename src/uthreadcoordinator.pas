unit uThreadCoordinator;

{$mode ObjFPC}{$H+}
{$interfaces corba}

interface

uses
  Classes, SysUtils, Contnrs, syncobjs;

type
  TThreadStringParamMethod = procedure (const param: String) of object;
  TThreadObjectParamMethod = procedure (const param: TObject) of object;

type

  { TMTCoordinator }

  TMTCoordinator = class
  private
    _stringMethod: TThreadStringParamMethod;
    _stringParam: String;
    _objectMethod: TThreadObjectParamMethod;
    _objectParam: TObject;
  private
    procedure callStringParamMethodInMainThread;
    procedure callObjectParamMethodInMainThread;
  public
    procedure runInMainThread( const method: TThreadStringParamMethod; const param: String );
    procedure runInMainThread( const method: TThreadObjectParamMethod; const param: TObject );
  public
    class procedure ui( const method: TThreadStringParamMethod; const param: String ); overload;
    class procedure ui( const method: TThreadObjectParamMethod; const param: TObject ); overload;
    class procedure ui( const method: TThreadMethod ); overload;
  end;

type

  { TBGInfo }

  TBGInfo = class
    manager: TComponent;
    thread: TThread;
    forceNewThread: Boolean;        // todo: the callback needs to be refined

    owner: TComponent;
    data: TObject;

    onStarting: TThreadMethod;
    onStartingUI: TThreadMethod;
    onStartingUIWithData: TThreadObjectParamMethod;

    onExecute: TThreadMethod;
    onExecuteWithData: TThreadObjectParamMethod;

    onFinished: TThreadMethod;
    onFinishedUI: TThreadMethod;
    onFinishedUIWithData: TThreadObjectParamMethod;

    tag: String;
  end;

  { TBGThread }

  TBGThread = class( TThread )
  private
    _info: TBGInfo;
  private
    procedure safeOnStartingUI;
    procedure safeOnFinishedUI;
  public
    constructor Create( const info: TBGInfo );
    procedure Execute; override;
  end;

  { TBGManager }

  TBGManager = class( TComponent )
  private
    _lock: TCriticalSection;
    _list: TObjectList;
  private
    procedure terminateOwner( const BGOwner: TComponent );
  public
    constructor Create; reintroduce;
    destructor Destroy; override;
  public
    // TComponent
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    // TBGManager
    procedure onBGFinished(const info: TBGInfo);
  public
    procedure background(const info: TBGInfo);
    procedure background(const BGOwner: TComponent; const onExecute: TThreadMethod; const onFinishedUI: TThreadMethod);
  end;

var
  BGManager: TBGManager;

implementation

{ TMTCoordinator }

procedure TMTCoordinator.callStringParamMethodInMainThread;
begin
  _stringMethod( _stringParam );
end;

procedure TMTCoordinator.callObjectParamMethodInMainThread;
begin
  _objectMethod( _objectParam );
end;

procedure TMTCoordinator.runInMainThread(
  const method: TThreadStringParamMethod;
  const param: String);
begin
  _stringMethod:= method;
  _stringParam:= param;
  TThread.Synchronize( nil, @self.callStringParamMethodInMainThread );
end;

procedure TMTCoordinator.runInMainThread(
  const method: TThreadObjectParamMethod;
  const param: TObject);
begin
  _objectMethod:= method;
  _objectParam:= param;
  TThread.Synchronize( nil, @self.callObjectParamMethodInMainThread );
end;

class procedure TMTCoordinator.ui(const method: TThreadMethod);
begin
  TThread.Synchronize( nil, method );
end;

class procedure TMTCoordinator.ui(
  const method: TThreadStringParamMethod;
  const param: String);
var
  mtc: TMTCoordinator;
begin
  mtc:= TMTCoordinator.Create;
  mtc.runInMainThread( method, param );
  mtc.Free;
end;

class procedure TMTCoordinator.ui(
  const method: TThreadObjectParamMethod;
  const param: TObject);
var
  mtc: TMTCoordinator;
begin
  mtc:= TMTCoordinator.Create;
  mtc.runInMainThread( method, param );
  mtc.Free;
end;

{ TBGThread }

constructor TBGThread.Create(const info: TBGInfo);
begin
  Inherited Create( True );
  _info:= info;
end;

procedure TBGThread.safeOnStartingUI;
begin
  {
    the Owner might be destroyed while the callbacks are being synchronized to the Main Thread.
    similarly, the thread may have already been terminated.
    therefore, it is necessary to check again after synchronization to the Main Thread.
    at this time, there is no risk of another thread releasing the Owner, because the LCL
    specification dictates that controls should only be released within the Main Thread.
  }
  if self.Terminated or (_info.owner=nil) then
    Exit;

  if Assigned(_info.onStartingUI) then
    _info.onStartingUI()
  else if Assigned(_info.onStartingUIWithData) then
    _info.onStartingUIWithData( _info.data );
end;

procedure TBGThread.safeOnFinishedUI;
begin
  // see TBGThread.safeOnStartingUI()
  if self.Terminated then
    Exit;

  if Assigned(_info.onFinishedUI) then
    _info.onFinishedUI()
  else if Assigned(_info.onFinishedUIWithData) then
    _info.onFinishedUIWithData( _info.data );
end;

procedure TBGThread.Execute;
begin
  try
    if Assigned(_info.onStarting) then
      _info.onStarting()
    else
      TMTCoordinator.ui( @self.safeOnStartingUI );

    if Assigned(_info.onExecute) then
      _info.onExecute()
    else if Assigned(_info.onExecuteWithData) then
      _info.onExecuteWithData( _info.data );

    if self.Terminated then
      Exit;

    if Assigned(_info.onFinished) then
      _info.onFinished()
    else
      TMTCoordinator.ui( @self.safeOnFinishedUI );
  finally
    TBGManager(_info.manager).onBGFinished( _info );
  end;
end;

{ TBGManager }

procedure TBGManager.terminateOwner(const BGOwner: TComponent);
var
  info: TBGInfo;
  i: Integer;
begin
  _lock.Acquire;
  try
    for i:= 0 to _list.Count-1 do begin
      info:= TBGInfo( _list[i] );
      if info.owner = BGOwner then begin
        info.owner.RemoveFreeNotification( self );
        info.owner:= nil;
        info.thread.Terminate;
      end;
    end;
  finally
    _lock.Release;
  end;
end;

constructor TBGManager.Create;
begin
  _lock:= TCriticalSection.Create;
  _list:= TObjectList.Create;
end;

destructor TBGManager.Destroy;
begin
  FreeAndNil( _list );
  FreeAndNil( _lock );
end;

procedure TBGManager.Notification(AComponent: TComponent; Operation: TOperation);
begin
  inherited;
  if Operation = opRemove then
    terminateOwner( AComponent );
end;

procedure TBGManager.onBGFinished(const info: TBGInfo);
begin
  _lock.Acquire;
  try
    _list.Remove( info );
    // don't call info.owner.RemoveFreeNotification(),
    // maybe it still has other background threads
    // we could consider iterating through _list to check if info.owner remains,
    // but it doesn't seem necessary for now
  finally
    _lock.Release;
  end;
end;

procedure TBGManager.background(const info: TBGInfo);
  function needNewThread: Boolean;
  begin
    Result:= True;
    if info.forceNewThread then
      Exit;
    Result:= GetCurrentThreadId = MainThreadID;
  end;

  procedure setThread;
  begin
    if needNewThread then begin
      info.thread:= TBGThread.Create( info );
      info.thread.Start;
    end else begin
      info.thread:= TThread.CurrentThread;
    end;
  end;

begin
  _lock.Acquire;
  try
    _list.Add( info );
    if Assigned(info.owner) then
      info.owner.FreeNotification( self );
    setThread;
  finally
    _lock.Release;
  end;
end;

procedure TBGManager.background(
  const BGOwner: TComponent;
  const onExecute: TThreadMethod;
  const onFinishedUI: TThreadMethod );
var
  info: TBGInfo;
begin
  info:= TBGInfo.Create;
  info.owner:= BGOwner;
  info.onExecute:= onExecute;
  info.onFinishedUI:= onFinishedUI;
  self.background( info );
end;

initialization
  BGManager:= TBGManager.Create;

finalization;
  FreeAndNil( BGManager );

end.

