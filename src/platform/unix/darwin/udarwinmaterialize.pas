unit uDarwinMaterialize;

{$mode objfpc}{$H+}
{$modeswitch cblocks}
{$modeswitch objectivec1}

{
  Materializes "lazy" source files on macOS (files whose content has not
  been delivered to the local disk yet).

  Some applications (for example Windows App / Microsoft Remote Desktop)
  put a placeholder file on the pasteboard. The placeholder has the final
  size, but no allocated blocks (st_blocks = 0), and every ordinary read
  returns zero bytes. The application registers itself as an NSFilePresenter
  for that URL and only writes the real content when someone performs a
  coordinated read through NSFileCoordinator.

  TDarwinFileMaterializer runs such a coordinated read on a background thread
  so that the caller (the file operation worker thread) can stay responsive:
  it can report progress, check for cancellation and wait as long as needed
  for large or slow transfers.
}

interface

uses
  Classes, SysUtils, SyncObjs, BaseUnix, CocoaAll;

type
  TFileMaterializeState = (
    fmsRunning,   // coordination is in progress (the presenter is delivering)
    fmsDone,      // file content has been delivered and is now on disk
    fmsNoChange,  // coordination finished, but the file is still a placeholder
    fmsFailed     // coordination returned an error
  );

  TCoordinatorReader = reference to procedure(url: NSURL); cdecl; cblock;

  TDarwinFileMaterializer = class;

  { Thread that performs the (blocking) coordinated read. }
  TDarwinCoordinatorThread = class(TThread)
  private
    FOwner: TDarwinFileMaterializer;
  protected
    procedure Execute; override;
  public
    constructor Create(AOwner: TDarwinFileMaterializer);
  end;

  { Performs a coordinated read of a single placeholder file. }
  TDarwinFileMaterializer = class
  private
    FPath: String;
    FURL: NSURL;
    FCoordinator: NSFileCoordinator;
    FReader: TCoordinatorReader;
    FThread: TDarwinCoordinatorThread;
    FLock: TCriticalSection;
    FThreadFinished: Boolean;
    FErrorCode: Integer;
    FErrorMessage: String;
  public
    constructor Create(const APath: String);
    destructor Destroy; override;

    { Returns True when the file looks like a placeholder: a regular file
      with a non-zero size but no allocated blocks. }
    class function IsPlaceholder(const APath: String; out ASize: Int64): Boolean;

    { Starts the coordinated read. Returns False when the file does not look
      like a placeholder (or the materializer was already started). }
    function Start: Boolean;

    { Non-blocking status query. DeliveredBytes is an estimate of the file
      content that has already reached the disk (st_blocks * 512). }
    function Poll(out DeliveredBytes: Int64): TFileMaterializeState;

    { Cancels a pending coordinated read. Thread-safe. }
    procedure Cancel;

    property ErrorMessage: String read FErrorMessage;
  end;

implementation

{ The accessor block is invoked by NSFileCoordinator once the coordinated
  read has been granted, i.e. after every NSFilePresenter has finished
  saving its changes. It has nothing to do itself: FPC 3.2 supports only a
  global procedure or an object method as a block body, and a global
  procedure is the safe choice here. }
procedure CoordinatorAccessor(url: NSURL);
begin
  // Nothing to do: after the coordinator call returns we check the file.
end;

constructor TDarwinCoordinatorThread.Create(AOwner: TDarwinFileMaterializer);
begin
  FOwner := AOwner;
  FreeOnTerminate := False;
  inherited Create(True);
end;

procedure TDarwinCoordinatorThread.Execute;
var
  AError: NSError;
  Block: Pointer;
begin
  AError := nil;
  Block := Pointer(FOwner.FReader);
  FOwner.FCoordinator.coordinateReadingItemAtURL_options_error_byAccessor(
    FOwner.FURL, 0, @AError, Block);
  FOwner.FLock.Acquire;
  try
    if AError <> nil then
    begin
      FOwner.FErrorCode := AError.code;
      if AError.localizedDescription <> nil then
        FOwner.FErrorMessage := String(AError.localizedDescription.UTF8String);
    end;
    FOwner.FThreadFinished := True;
  finally
    FOwner.FLock.Release;
  end;
end;

constructor TDarwinFileMaterializer.Create(const APath: String);
begin
  inherited Create;
  FPath := APath;
  FLock := TCriticalSection.Create;
  FURL := NSURL.fileURLWithPath(NSString.stringWithUTF8String(PChar(APath)));
  FCoordinator := NSFileCoordinator.alloc.initWithFilePresenter(nil);
  FReader := @CoordinatorAccessor;
end;

destructor TDarwinFileMaterializer.Destroy;
begin
  if FThread <> nil then
  begin
    FLock.Acquire;
    try
      if not FThreadFinished then
        FCoordinator.cancel;
    finally
      FLock.Release;
    end;
    FThread.WaitFor;
    FThread.Free;
    FThread := nil;
  end;
  if FCoordinator <> nil then
    FCoordinator.release;
  FLock.Free;
  inherited Destroy;
end;

class function TDarwinFileMaterializer.IsPlaceholder(const APath: String;
  out ASize: Int64): Boolean;
var
  AStat: BaseUnix.Stat;
begin
  Result := False;
  ASize := 0;
  if fpLStat(PChar(APath), AStat) = 0 then
  begin
    ASize := AStat.st_size;
    Result := fpS_ISREG(AStat.st_mode) and (AStat.st_size > 0) and (AStat.st_blocks = 0);
  end;
end;

function TDarwinFileMaterializer.Start: Boolean;
var
  ASize: Int64;
begin
  Result := False;
  if FThread <> nil then Exit;
  if not IsPlaceholder(FPath, ASize) then Exit;
  FThread := TDarwinCoordinatorThread.Create(Self);
  FThread.Start;
  Result := True;
end;

function TDarwinFileMaterializer.Poll(out DeliveredBytes: Int64): TFileMaterializeState;
var
  AStat: BaseUnix.Stat;
  HasStat: Boolean;
  IsFinished: Boolean;
  ErrorCode: Integer;
begin
  DeliveredBytes := 0;
  FLock.Acquire;
  try
    IsFinished := FThreadFinished;
    ErrorCode := FErrorCode;
  finally
    FLock.Release;
  end;

  HasStat := fpLStat(PChar(FPath), AStat) = 0;
  if HasStat then
  begin
    DeliveredBytes := AStat.st_blocks * 512;
    if DeliveredBytes > AStat.st_size then
      DeliveredBytes := AStat.st_size;
  end;

  if ErrorCode <> 0 then
    Exit(fmsFailed);

  if not IsFinished then
    Exit(fmsRunning);

  // The coordinated read has finished: any presenter has saved its changes.
  // Check whether the file is still empty.
  if HasStat and (AStat.st_blocks > 0) then
    Exit(fmsDone);
  Exit(fmsNoChange);
end;

procedure TDarwinFileMaterializer.Cancel;
begin
  if FCoordinator <> nil then
    FCoordinator.cancel;
end;

end.
