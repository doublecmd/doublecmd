unit uThreadCoordinator;

{
  MT: Main Thread / UI Thread
  BG: BackGround / Background Thread / Worker Thread
}

{$mode ObjFPC}{$H+}
{$modeswitch duplicatelocals}
{$interfaces corba}

interface

uses
  Classes, SysUtils, Contnrs, syncobjs;

type
  TThreadStringParamMethod = procedure (const param: String) of object;
  TThreadObjectParamMethod = procedure (const param: TObject) of object;
  TThreadStringParamRegularMethod = procedure (const param: String);
  TThreadObjectParamRegularMethod = procedure (const param: TObject);

type

  { TMTCoordinator }

  TMTCoordinator = class
  private
    _stringMethod: TThreadStringParamMethod;
    _stringRegularMethod: TThreadStringParamRegularMethod;
    _stringParam: String;
    _objectMethod: TThreadObjectParamMethod;
    _objectRegularMethod: TThreadObjectParamRegularMethod;
    _objectParam: TObject;
  private
    procedure callStringParamMethodInMainThread;
    procedure callStringParamRegularMethodInMainThread;
    procedure callObjectParamMethodInMainThread;
    procedure callObjectParamRegularMethodInMainThread;
  public
    procedure runInMainThread( const method: TThreadStringParamMethod; const param: String );
    procedure runInMainThread( const method: TThreadStringParamRegularMethod; const param: String );
    procedure runInMainThread( const method: TThreadObjectParamMethod; const param: TObject );
    procedure runInMainThread( const method: TThreadObjectParamRegularMethod; const param: TObject );
  public
    class function isMainThread: Boolean; inline;
    class function isBackgroundThread: Boolean; inline;
  public
    class procedure ui( const method: TThreadStringParamMethod; const param: String ); overload;
    class procedure ui( const method: TThreadStringParamRegularMethod; const param: String ); overload;
    class procedure ui( const method: TThreadObjectParamMethod; const param: TObject ); overload;
    class procedure ui( const method: TThreadObjectParamRegularMethod; const param: TObject ); overload;
    class procedure ui( const method: TThreadMethod ); overload;
  end;

type

  { TBGTask }

  TBGTask = class
    manager: TComponent;
    owner: TComponent;

    thread: TThread;
    forceNewThread: Boolean;
    forceCurrentThread: Boolean;

    data: TObject;
    ownsData: Boolean;

    onStarting: TThreadMethod;
    onStartingUI: TThreadMethod;
    onStartingUIWithData: TThreadObjectParamMethod;

    onExecute: TThreadMethod;
    onExecuteWithData: TThreadObjectParamMethod;

    onFinished: TThreadMethod;
    onFinishedUI: TThreadMethod;
    onFinishedUIWithData: TThreadObjectParamMethod;

    tag: String;
  public
    constructor Create(
      const owner: TComponent;
      const onExecuteWithData: TThreadObjectParamMethod;
      const data: TObject );
  end;

  { TBGThread }

  TBGThread = class( TThread )
  private
    _task: TBGTask;
    _cancelled: LongInt;
    function Cancelled: Boolean;
    procedure Cancel;
  private
    procedure safeOnStartingUI;
    procedure safeOnFinishedUI;
  protected
    procedure Execute; override;
  public
    constructor Create( const task: TBGTask );
  end;

  { TBGManager }

  TBGManager = class( TComponent )
  private
    _lock: TCriticalSection;
    _list: TObjectList;
    _shuttingDown: Boolean;
  private
    procedure terminateTaskOfOwner( const BGOwner: TComponent );
  public
    constructor Create; reintroduce;
    destructor Destroy; override;
  public
    // TComponent
    procedure Notification(AComponent: TComponent; Operation: TOperation); override;
    // TBGManager
    procedure onBGFinished(const task: TBGTask);
  public
    function HasTasks(AOwner: TComponent = nil): Boolean;
    function TryBeginShutdown: Boolean;
    property ShuttingDown: Boolean read _shuttingDown;
    procedure background(const task: TBGTask);
  end;

var
  BGManager: TBGManager;

implementation

{ TMTCoordinator }

procedure TMTCoordinator.callStringParamMethodInMainThread;
begin
  _stringMethod( _stringParam );
end;

procedure TMTCoordinator.callStringParamRegularMethodInMainThread;
begin
  _stringRegularMethod( _stringParam );
end;

procedure TMTCoordinator.callObjectParamMethodInMainThread;
begin
  _objectMethod( _objectParam );
end;

procedure TMTCoordinator.callObjectParamRegularMethodInMainThread;
begin
  _objectRegularMethod( _objectParam );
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
  const method: TThreadStringParamRegularMethod;
  const param: String);
begin
  _stringRegularMethod:= method;
  _stringParam:= param;
  TThread.Synchronize( nil, @self.callStringParamRegularMethodInMainThread );
end;

procedure TMTCoordinator.runInMainThread(
  const method: TThreadObjectParamMethod;
  const param: TObject);
begin
  _objectMethod:= method;
  _objectParam:= param;
  TThread.Synchronize( nil, @self.callObjectParamMethodInMainThread );
end;

procedure TMTCoordinator.runInMainThread(
  const method: TThreadObjectParamRegularMethod;
  const param: TObject);
begin
  _objectRegularMethod:= method;
  _objectParam:= param;
  TThread.Synchronize( nil, @self.callObjectParamRegularMethodInMainThread );
end;

class function TMTCoordinator.isMainThread: Boolean;
begin
  Result:= ( GetCurrentThreadID = MainThreadID );
end;

class function TMTCoordinator.isBackgroundThread: Boolean;
begin
  Result:= NOT isMainThread;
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
  const method: TThreadStringParamRegularMethod;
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

class procedure TMTCoordinator.ui(
  const method: TThreadObjectParamRegularMethod;
  const param: TObject);
var
  mtc: TMTCoordinator;
begin
  mtc:= TMTCoordinator.Create;
  mtc.runInMainThread( method, param );
  mtc.Free;
end;

{ TBGTask }

constructor TBGTask.Create(
  const owner: TComponent;
  const onExecuteWithData: TThreadObjectParamMethod;
  const data: TObject );
begin
  self.owner:= owner;
  self.onExecuteWithData:= onExecuteWithData;
  self.data:= data;
  self.ownsData:= True;
end;

{ TBGThread }

constructor TBGThread.Create(const task: TBGTask);
begin
  Inherited Create( True );
  _task:= task;
end;

// Terminate before the RTL enters Execute can skip its finally block
// and leave a permanent registration. Cancel the work, not the thread.
procedure TBGThread.Cancel;
begin
  InterlockedExchange(_cancelled, 1);
end;

function TBGThread.Cancelled: Boolean;
begin
  Result:= InterlockedCompareExchange(_cancelled, 0, 0) <> 0;
end;

procedure TBGThread.safeOnStartingUI;
begin
  {
    the Owner might be destroyed while the callbacks are being synchronized to the Main Thread.
    similarly, the work may already have been cancelled.
    therefore, it is necessary to check again after synchronization to the Main Thread.
    at this time, there is no risk of another thread releasing the Owner, because the LCL
    specification dictates that controls should only be released within the Main Thread.
  }
  if Cancelled then
    Exit;

  if Assigned(_task.onStartingUI) then
    _task.onStartingUI()
  else if Assigned(_task.onStartingUIWithData) then
    _task.onStartingUIWithData( _task.data );
end;

procedure TBGThread.safeOnFinishedUI;
begin
  // see also: notes in TBGThread.safeOnStartingUI()
  if Cancelled then
    Exit;

  if Assigned(_task.onFinishedUI) then
    _task.onFinishedUI()
  else if Assigned(_task.onFinishedUIWithData) then
    _task.onFinishedUIWithData( _task.data );
end;

procedure TBGThread.Execute;
begin
  try
    if Cancelled then Exit;
    if Assigned(_task.onStarting) then
      _task.onStarting()
    else
      TMTCoordinator.ui( @self.safeOnStartingUI );

    if Cancelled then Exit;
    if Assigned(_task.onExecute) then
      _task.onExecute()
    else if Assigned(_task.onExecuteWithData) then
      _task.onExecuteWithData( _task.data );

    if Cancelled then
      Exit;

    if Assigned(_task.onFinished) then
      _task.onFinished()
    else
      TMTCoordinator.ui( @self.safeOnFinishedUI );
  finally
    TBGManager(_task.manager).onBGFinished( _task );
  end;
end;

{ TBGManager }

procedure TBGManager.terminateTaskOfOwner(const BGOwner: TComponent);
var
  task: TBGTask;
  i: Integer;
begin
  _lock.Acquire;
  try
    for i:= 0 to _list.Count-1 do begin
      task:= TBGTask( _list[i] );
      if task.owner = BGOwner then begin
        task.owner.RemoveFreeNotification( self );
        task.owner:= nil;
        TBGThread(task.thread).Cancel;
      end;
    end;
  finally
    _lock.Release;
  end;
end;

constructor TBGManager.Create;
begin
  _lock:= TCriticalSection.Create;
  _list:= TObjectList.Create;  // owns Object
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
    terminateTaskOfOwner( AComponent );
end;

procedure TBGManager.onBGFinished(const task: TBGTask);
begin
  // Releasing a file source may call back into the UI. Keep the task
  // registered for the whole cleanup without holding the manager lock.
  try
    if task.ownsData then task.data.Free;
  finally
    _lock.Acquire;
    try
      _list.Remove(task);
    finally
      _lock.Release;
    end;
  end;
end;

// Called on the UI thread. A tab owns its controls indirectly. At quit
// count every registration, even if the original owner has gone away.
function TBGManager.HasTasks(AOwner: TComponent): Boolean;
var
  I: Integer;
  Component: TComponent;
begin
  _lock.Acquire;
  try
    if AOwner = nil then Exit(_list.Count <> 0);
    for I:= 0 to _list.Count - 1 do
    begin
      Component:= TBGTask(_list[I]).owner;
      while Assigned(Component) do
      begin
        if Component = AOwner then Exit(True);
        Component:= Component.Owner;
      end;
    end;
    Result:= False;
  finally
    _lock.Release;
  end;
end;

// Commit only after all prompts and message dispatch. A failed attempt
// leaves the manager accepting work for an explicit retry.
function TBGManager.TryBeginShutdown: Boolean;
begin
  _lock.Acquire;
  try
    Result:= _list.Count = 0;
    if Result then _shuttingDown:= True;
  finally
    _lock.Release;
  end;
end;

procedure TBGManager.background(const task: TBGTask);
var
  Accepted: Boolean;

  function needNewThread: Boolean;
  begin
    if task.forceNewThread then
      Exit( True );
    if task.forceCurrentThread then
      Exit( False );
    Result:= TMTCoordinator.isMainThread;
  end;

  procedure run;
  var
    Worker: TBGThread;
  begin
    // Execute removes the task, so never read task.thread afterwards.
    Worker:= TBGThread(task.thread);
    if needNewThread then
    begin
      Worker.FreeOnTerminate:= True;
      Worker.Start;
    end
    else
    begin
      try
        Worker.Execute;
      finally
        Worker.Free;
      end;
    end;
  end;

begin
  Accepted:= False;
  try
    _lock.Acquire;
    try
      if _shuttingDown then Exit;
      task.manager:= Self;
      if Assigned(task.owner) then
        task.owner.FreeNotification(Self);
      task.thread:= TBGThread.Create(task);
      _list.Add(task);
      Accepted:= True;
    finally
      _lock.Release;
    end;
  finally
    if not Accepted then
    begin
      task.thread.Free;
      if task.ownsData then task.data.Free;
      task.Free;
    end;
  end;

  run();
end;

initialization
  BGManager:= TBGManager.Create;

finalization;
  FreeAndNil( BGManager );

end.

