{
   Double Commander
   -------------------------------------------------------------------------
   Receiving files that another application drops as file promises (macOS).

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

unit uDarwinFilePromise;

{$mode objfpc}{$H+}
{$modeswitch objectivec1}
{$modeswitch cblocks}

interface

uses
  Classes, SysUtils, CocoaAll;

type
  TFilePromiseReaderBlock = reference to procedure(fileURL: NSURL;
    errorOrNil: NSError) cblock; cdecl;

  { AppKit's receiver of a file promise (macOS 10.12+), missing from the
    Free Pascal headers. }
  NSFilePromiseReceiver = objcclass external (NSObject)
  public
    class function readableDraggedTypes: NSArray; message 'readableDraggedTypes';
    function fileNames: NSArray; message 'fileNames';
    procedure receivePromisedFilesAtDestination_options_operationQueue_reader(
      destinationDir: NSURL; options: NSDictionary;
      operationQueue: NSOperationQueue; reader: TFilePromiseReaderBlock);
      message 'receivePromisedFilesAtDestination:options:operationQueue:reader:';
  end;

  TFilePromiseDrop = class;

  { Received holds the full paths of the files that arrived, Failed one
    message per file that did not. Both belong to the sender and are valid
    only during the call. }
  TFilePromiseDoneEvent = procedure(Sender: TFilePromiseDrop;
    Received, Failed: TStringList) of object;

  { Receives the file promises of one drop into a directory and reports once,
    on the main thread, when every promised file has arrived or failed.

    How many times AppKit calls the reader is not something this object can
    know for certain, so it never frees itself: a call after the report must
    still find it alive. All drops are freed when the program ends. }
  TFilePromiseDrop = class
  private
    FOnDone: TFilePromiseDoneEvent;
    FDropPoint: TPoint;
    FProxy: NSObject;
    FPending: Integer;
    FDone: Boolean;
    FReceived: TStringList;
    FFailed: TStringList;
    procedure PromiseRead(fileURL: NSURL; errorOrNil: NSError); cdecl;
  public
    constructor Create(AOnDone: TFilePromiseDoneEvent; const ADropPoint: TPoint);
    { Only for the unit finalization: see the class comment. }
    destructor Destroy; override;
    { Promises: the NSFilePromiseReceiver objects of the drop, at least one.
      StagingDir must exist. }
    procedure Start(Promises: NSArray; const StagingDir: String);
    { The receiver of the report is gone: the files are still received, but
      nobody is told. }
    procedure Detach;
    { Called on the main thread for every promised file. Calls after the
      report are ignored: their file stays in the staging directory. }
    procedure Arrived(Item: NSArray);
    property DropPoint: TPoint read FDropPoint;
  end;

{ The NSFilePromiseReceiver objects on the pasteboard, or nil if there are none. }
function PasteboardFilePromises(Pasteboard: NSPasteboard): NSArray;

implementation

uses
  Math, Forms, uDarwinUtil, uLng;

type
  { Carries a promise result from the background queue to the main thread. }
  TFilePromiseProxy = objcclass(NSObject)
  private
    FOwner: TFilePromiseDrop;
  public
    procedure arrived(Item: NSArray); message 'arrived:';
  end;

var
  PromiseQueue: NSOperationQueue = nil;
  // Every drop ever created; they are freed at finalization.
  AllDrops: TFPList = nil;

procedure TFilePromiseProxy.arrived(Item: NSArray);
begin
  // Called from the run loop: an exception must not unwind through it.
  try
    FOwner.Arrived(Item);
  except
    Application.HandleException(nil);
  end;
end;

{ One queue for all drops, created on first use and kept for the life of the
  program, so that no drop has to decide when a queue it used may go. }
function GetPromiseQueue: NSOperationQueue;
begin
  if PromiseQueue = nil then
    PromiseQueue := NSOperationQueue.alloc.init;
  Result := PromiseQueue;
end;

function PasteboardFilePromises(Pasteboard: NSPasteboard): NSArray;
var
  AClass: pobjc_class;
begin
  AClass := NSFilePromiseReceiver.classClass;
  Result := Pasteboard.readObjectsForClasses_options(
              NSArray.arrayWithObjects_count(@AClass, 1), nil);
  if Assigned(Result) and (Result.count = 0) then
    Result := nil;
end;

{ TFilePromiseDrop }

constructor TFilePromiseDrop.Create(AOnDone: TFilePromiseDoneEvent;
  const ADropPoint: TPoint);
begin
  inherited Create;
  FOnDone := AOnDone;
  FDropPoint := ADropPoint;
  FReceived := TStringList.Create;
  FFailed := TStringList.Create;
  FProxy := TFilePromiseProxy.alloc.init;
  TFilePromiseProxy(FProxy).FOwner := Self;
  if AllDrops = nil then
    AllDrops := TFPList.Create;
  AllDrops.Add(Self);
end;

destructor TFilePromiseDrop.Destroy;
begin
  FProxy.release;
  FReceived.Free;
  FFailed.Free;
  inherited Destroy;
end;

procedure TFilePromiseDrop.Start(Promises: NSArray; const StagingDir: String);
var
  I: Integer;
  Destination: NSURL;
begin
  // AppKit requires the same destination for every receiver of a drag.
  Destination := NSURL.fileURLWithPath_isDirectory(StringToNSString(StagingDir), True);
  for I := 0 to Integer(Promises.count) - 1 do
    NSFilePromiseReceiver(Promises.objectAtIndex(I))
      .receivePromisedFilesAtDestination_options_operationQueue_reader(
         Destination, nil, GetPromiseQueue, @PromiseRead);

  // Counted only now: fileNames is empty until the promise has been called in
  // (NSFilePromiseReceiver.h). A receiver of a source using the pre-10.12 API
  // can promise several files, and the reader is assumed to be called once
  // for each of them.
  // No reader call can be handled before this returns: they are delivered
  // through the main thread's run loop.
  FPending := 0;
  for I := 0 to Integer(Promises.count) - 1 do
    Inc(FPending, Max(1, Integer(NSFilePromiseReceiver(Promises.objectAtIndex(I)).fileNames.count)));
end;

procedure TFilePromiseDrop.Detach;
begin
  FOnDone := nil;
end;

{ Runs on the promise queue, not on the main thread. It only packs the result
  and hands it over: nothing here touches Pascal state shared with the main
  thread. }
procedure TFilePromiseDrop.PromiseRead(fileURL: NSURL; errorOrNil: NSError); cdecl;
var
  Objects: array[0..1] of id;
begin
  if Assigned(fileURL) then Objects[0] := fileURL else Objects[0] := NSNull.null;
  if Assigned(errorOrNil) then Objects[1] := errorOrNil else Objects[1] := NSNull.null;
  FProxy.performSelectorOnMainThread_withObject_waitUntilDone(
    objcselector('arrived:'), NSArray.arrayWithObjects_count(@Objects[0], 2), False);
end;

procedure TFilePromiseDrop.Arrived(Item: NSArray);
var
  URL: NSURL = nil;
  Error: NSError = nil;
  Name, Reason: String;
begin
  if FDone then Exit;

  if Item.objectAtIndex(0) <> NSNull.null then URL := NSURL(Item.objectAtIndex(0));
  if Item.objectAtIndex(1) <> NSNull.null then Error := NSError(Item.objectAtIndex(1));

  if (Error = nil) and Assigned(URL) then
    FReceived.Add(String(URL.path.UTF8String))
  else
  begin
    if Assigned(URL) then Name := String(URL.lastPathComponent.UTF8String) else Name := '?';
    if Assigned(Error) then Reason := String(Error.localizedDescription.UTF8String) else Reason := '';
    FFailed.Add(Format(rsMsgCannotReceivePromisedFile, [Name, Reason]));
  end;

  Dec(FPending);
  if FPending > 0 then Exit;

  FDone := True;
  try
    if Assigned(FOnDone) then
      FOnDone(Self, FReceived, FFailed);
  finally
    FOnDone := nil;
    FReceived.Clear;
    FFailed.Clear;
  end;
end;

procedure FreeAllDrops;
var
  I: Integer;
begin
  if AllDrops = nil then Exit;
  for I := 0 to AllDrops.Count - 1 do
    TObject(AllDrops[I]).Free;
  FreeAndNil(AllDrops);
end;

finalization
  FreeAllDrops;

end.
