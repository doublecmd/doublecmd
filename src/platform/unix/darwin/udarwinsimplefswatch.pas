unit uDarwinSimpleFSWatch;

{$mode delphi}
{$modeswitch objectivec2}

interface

uses
  Classes, SysUtils,
  uDarwinFSWatch;

type
  // MacOS Simple File Sytem Watcher (only one watchPath)

  { TSimpleDarwinFSWatcher }

  TSimpleDarwinFSWatcher = class( TThread )
  private
    _monitor: TDarwinFSWatcher;
    _callback: TDarwinFSWatchCallBack;
    _event: TDarwinFSWatchEvent;
    procedure deliver;
  protected
    procedure Execute; override;
    procedure handleEvent( event:TDarwinFSWatchEvent );
  public
    procedure stop();
    constructor Create( const path:String; const callback:TDarwinFSWatchCallBack );
    destructor Destroy; override;
  public
    property monitor: TDarwinFSWatcher read _monitor;
  end;

implementation

{ TSimpleDarwinFSWatcher }

procedure TSimpleDarwinFSWatcher.Execute;
begin
  _monitor.start();
end;

procedure TSimpleDarwinFSWatcher.handleEvent( event:TDarwinFSWatchEvent );
begin
  // The owner can stop us from the UI thread with its observer lock
  // held. Dispatch on that thread and keep the borrowed event alive.
  _event:= event;
  try
    Synchronize(deliver);
  finally
    _event:= nil;
  end;
end;

procedure TSimpleDarwinFSWatcher.deliver;
begin
  if not Terminated then _callback(_event);
end;

procedure TSimpleDarwinFSWatcher.stop();
begin
  Terminate;
  _monitor.terminate();
end;

constructor TSimpleDarwinFSWatcher.Create(
  const path:String;
  const callback:TDarwinFSWatchCallBack );
begin
  inherited Create(True);
  _callback:= callback;
  _monitor:= TDarwinFSWatcher.create( handleEvent );
  _monitor.addPath( path );
end;

destructor TSimpleDarwinFSWatcher.Destroy;
begin
  if Assigned(_monitor) then stop;
  inherited Destroy; // join before freeing the callback target
  FreeAndNil(_monitor);
end;

end.

