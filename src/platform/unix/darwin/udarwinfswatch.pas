{
   Double Commander
   -------------------------------------------------------------------------
   This unit contains specific DARWIN FSEvent functions.

   Copyright (C) 2023-2026 Alexander Koblov (alexx2000@mail.ru)
   Copyright (C) 2023-2026 Rich Chang (rich2014.git@outlook.com)

   This library is free software; you can redistribute it and/or
   modify it under the terms of the GNU Lesser General Public
   License as published by the Free Software Foundation; either
   version 2.1 of the License, or (at your option) any later version.

   This library is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
   Lesser General Public License for more details.

   You should have received a copy of the GNU General Public License
   along with this program. If not, see <http://www.gnu.org/licenses/>.

   Notes:
   1. multiple directories can be monitored at the same time.
      DC generally monitors more than 2 directories (possibly much more than 2),
      just one TDarwinFSWatcher needed.
   2. subdirectories monitor supported.
   3. file attributes monitoring is supported, and monitoring of adding files,
      renaming files, deleting files is also supported.
      for comparison, file attributes monitoring is missing with kqueue/kevent.
   4. renamed Event fully supported from MacOS 10.13
   5. CFRunLoop is used in TDarwinFSWatcher. because Currently, on Aarch64,
      Free Pascal is incompatible with DispatchQueue, which leads to crashes.
      it seems to be related to Blocks and ARC.
   6. Only the run loop thread owns the FSEvent stream. Callers publish
      paths under a short lock and signal a persistent run loop source.
      The source also keeps an empty watcher asleep until the next change.
}

unit uDarwinFSWatch;

{$mode delphi}
{$modeswitch objectivec2}

interface

uses
  Classes, SysUtils, Contnrs,
  MacOSAll, CocoaAll, BaseUnix;

type TDarwinFSWatchEventCategory = (
  ecAttribChanged, ecCoreAttribChanged, ecXattrChanged,
  ecStructChanged, ecCreated, ecRemoved, ecRenamed,
  ecRootChanged, ecChildChanged,
  ecFile, ecDir,
  ecDropabled );

type TDarwinFSWatchEventCategories = set of TDarwinFSWatchEventCategory;

type TInternalEvent = class
private
  path: String;
  renamedPath: String;  // only for Ranamed Event
  flags: FSEventStreamEventFlags;
  iNode: UInt64;
private
  function deepCopy(): TInternalEvent;
end;

type TDarwinFSWatchEventSession = class
private
  _list: TObjectList;
public
  constructor create; overload;
  constructor create( const amount:size_t; eventPaths:CFArrayRef; flags:FSEventStreamEventFlagsPtr );
  destructor destroy; override;
private
  function deepCopy(): TDarwinFSWatchEventSession;

  function count(): Integer;
  function getItem( index:Integer ): TInternalEvent;

  procedure adjustSymlinkIfNecessary( index:Integer; watchPath:String; watchRealPath:String );
  procedure adjustRenamedEventIfNecessary( index:Integer );
  function isRenamed( event:TInternalEvent ): Boolean;

  property items[index: Integer]: TInternalEvent read getItem; default;
end;

type TDarwinFSWatchEvent = class
private
  _categories: TDarwinFSWatchEventCategories;
  _watchPath: String;
  _fullPath: String;
  _renamedPath: String;
  _rawEventFlags: UInt32;
  _rawINode: UInt64;
private
  procedure createCategories;
  {%H-}constructor create( const aWatchPath:String; const internalEvent:TInternalEvent );
public
  function isDropabled(): Boolean;
  function categoriesToStr(): String;
  function rawEventFlagsToStr(): String;
public
  property categories: TDarwinFSWatchEventCategories read _categories;
  property watchPath: String read _watchPath;
  property fullPath: String read _fullPath;
  property renamedPath: String read _renamedPath;
  property rawEventFlags: UInt32 read _rawEventFlags;
  property rawINode: UInt64 read _rawINode;
end;

type TDarwinFSWatchCallBack = Procedure( event:TDarwinFSWatchEvent ) of object;

type 

{ TDarwinFSWatcher }

 TDarwinFSWatcher = class
private
  // Protected by _lock. Never start or stop a stream under this lock.
  _lock: NSLock;
  _watchPaths: NSMutableArray;
  _watchRealPaths: NSMutableArray;
  _watchSubtree: Boolean;
  _stopping: Boolean;
  _runLoop: CFRunLoopRef;
  _wakeSource: CFRunLoopSourceRef;

  // Only the watcher thread reads or writes these.
  _stream: FSEventStreamRef;
  _streamPaths: NSArray;
  _streamContext: FSEventStreamContext;
  _lastEventId: FSEventStreamEventId;

  _callback: TDarwinFSWatchCallBack;
  _latency: Integer;
  procedure wakeLocked;
  function updateStream(const paths: NSArray): Boolean;
  procedure closeStream;
  procedure setWatchSubtree(value: Boolean);
  procedure handleEvents( const originalSession:TDarwinFSWatchEventSession );
  procedure doCallback( const watchPath:String; const internalEvent:TInternalEvent );

public
  property watchSubtree: Boolean write setWatchSubtree;
  constructor create( const callback:TDarwinFSWatchCallBack; const latency:Integer=300 );
  destructor destroy; override;

  procedure start;
  procedure terminate;

  procedure addPath( path:String );
  procedure removePath( path:String );
  procedure clearPath;
end;

implementation

const
  kFSEventStreamCreateFlagUseExtendedData   = $00000040;
  kFSEventStreamEventFlagItemIsHardlink     = $00100000;
  kFSEventStreamEventFlagItemIsLastHardlink = $00200000;
  kFSEventStreamEventFlagItemCloned         = $00400000;

  CREATE_FLAGS= kFSEventStreamCreateFlagFileEvents
             or kFSEventStreamCreateFlagWatchRoot
             or kFSEventStreamCreateFlagNoDefer
             or kFSEventStreamCreateFlagUseCFTypes
             or kFSEventStreamCreateFlagUseExtendedData;

  NSAppKitVersionNumber10_13 = 1561;

var
  kFSEventStreamEventExtendedDataPathKey: CFStringRef;
  kFSEventStreamEventExtendedFileIDKey: CFStringRef;
  isFlagUseExtendedDataSupported: Boolean;

function StringToNSString(const S: String): NSString;
begin
  Result:= NSString(NSString.stringWithUTF8String(PAnsiChar(S)));
end;

constructor TDarwinFSWatchEvent.create( const aWatchPath:String; const internalEvent:TInternalEvent );
begin
  Inherited Create;
  _watchPath:= aWatchPath;
  _fullPath:= internalEvent.path;
  _renamedPath:= internalEvent.renamedPath;
  _rawEventFlags:= internalEvent.flags;
  _rawINode:= internalEvent.iNode;
  createCategories;
end;

procedure TDarwinFSWatchEvent.createCategories;
begin
  _categories:= [];

  if (_rawEventFlags and (
        kFSEventStreamEventFlagItemModified or
        kFSEventStreamEventFlagItemChangeOwner or
        kFSEventStreamEventFlagItemInodeMetaMod
     )) <> 0 then
    _categories += [ecAttribChanged, ecCoreAttribChanged];

  if (_rawEventFlags and (
        kFSEventStreamEventFlagItemFinderInfoMod or
        kFSEventStreamEventFlagItemXattrMod
     )) <> 0 then
    _categories += [ecAttribChanged, ecXattrChanged];

  if (_rawEventFlags and kFSEventStreamEventFlagItemCreated)<>0 then
    _categories += [ecStructChanged, ecCreated];
  if (_rawEventFlags and kFSEventStreamEventFlagItemRemoved)<>0 then
    _categories += [ecStructChanged, ecRemoved];
  if (_rawEventFlags and kFSEventStreamEventFlagItemRenamed)<>0 then
    _categories += [ecStructChanged, ecRenamed];

  if (_rawEventFlags and kFSEventStreamEventFlagRootChanged)<>0 then begin
    _categories += [ecRootChanged];
  end else begin
    if (_fullPath<>watchPath) and (_fullPath.CountChar(PathDelim)<>_watchPath.CountChar(PathDelim)+1) then begin
      if (_renamedPath.IsEmpty) or ((_renamedPath<>watchPath) and (_renamedPath.CountChar(PathDelim)<>_watchPath.CountChar(PathDelim)+1)) then
        _categories += [ecChildChanged];
    end;
  end;

  if (_rawEventFlags and kFSEventStreamEventFlagItemIsFile)<>0 then
    _categories += [ecFile];

  if (_rawEventFlags and kFSEventStreamEventFlagItemIsDir)<>0 then
    _categories += [ecDir];

  if _categories * [ecAttribChanged,ecStructChanged,ecRootChanged] = [] then
    _categories:= [ecDropabled];
end;

function TDarwinFSWatchEvent.isDropabled(): Boolean;
begin
  Result:= _categories = [ecDropabled];
end;

function TDarwinFSWatchEvent.categoriesToStr(): String;
begin
  Result:= EmptyStr;

  if ecAttribChanged in _categories then
    Result += '|Attrib';
  if ecCoreAttribChanged in _categories then
    Result += '|CoreAttrib';
  if ecXattrChanged in _categories then
    Result += '|Xattr';
  if ecStructChanged in _categories then
    Result += '|Struct';
  if ecCreated in _categories then
    Result += '|Created';
  if ecRemoved in _categories then
    Result += '|Removed';
  if ecRenamed in _categories then
    Result += '|Renamed';
  if ecRootChanged in _categories then
    Result += '|Root';
  if ecChildChanged in _categories then
    Result += '|Child';
  if ecDropabled in _categories then
    Result += '|Dropabled';

  Result:= Result.TrimLeft( '|' );
end;

function TDarwinFSWatchEvent.rawEventFlagsToStr(): String;
begin
  Result:= EmptyStr;

  if (_rawEventFlags and kFSEventStreamEventFlagItemModified)<>0 then
    Result += '|Modified';
  if (_rawEventFlags and kFSEventStreamEventFlagItemChangeOwner)<>0 then
    Result += '|ChangeOwner';
  if (_rawEventFlags and kFSEventStreamEventFlagItemInodeMetaMod)<>0 then
    Result += '|InodeMetaMod';
  if (_rawEventFlags and kFSEventStreamEventFlagItemFinderInfoMod)<>0 then
    Result += '|FinderInfoMod';
  if (_rawEventFlags and kFSEventStreamEventFlagItemXattrMod)<>0 then
    Result += '|XattrMod';

  if (_rawEventFlags and kFSEventStreamEventFlagItemCreated)<>0 then
    Result += '|Created';
  if (_rawEventFlags and kFSEventStreamEventFlagItemRemoved)<>0 then
    Result += '|Removed';
  if (_rawEventFlags and kFSEventStreamEventFlagItemRenamed)<>0 then
    Result += '|Renamed';

  if (_rawEventFlags and kFSEventStreamEventFlagRootChanged)<>0 then
    Result += '|RootChanged';

  if (_rawEventFlags and kFSEventStreamEventFlagItemIsFile)<>0 then
    Result += '|IsFile';
  if (_rawEventFlags and kFSEventStreamEventFlagItemIsDir)<>0 then
    Result += '|IsDir';
  if (_rawEventFlags and kFSEventStreamEventFlagItemIsSymlink)<>0 then
    Result += '|IsSymlink';
  if (_rawEventFlags and kFSEventStreamEventFlagItemIsHardlink)<>0 then
    Result += '|IsHardLink';
  if (_rawEventFlags and kFSEventStreamEventFlagItemIsLastHardlink)<>0 then
    Result += '|IsLastHardLink';

  if (_rawEventFlags and kFSEventStreamEventFlagMustScanSubDirs)<>0 then
    Result += '|ScanSubDirs';
  if (_rawEventFlags and kFSEventStreamEventFlagUserDropped)<>0 then
    Result += '|UserDropped';
  if (_rawEventFlags and kFSEventStreamEventFlagKernelDropped)<>0 then
    Result += '|KernelDropped';
  if (_rawEventFlags and kFSEventStreamEventFlagEventIdsWrapped)<>0 then
    Result += '|IdsWrapped';
  if (_rawEventFlags and kFSEventStreamEventFlagHistoryDone)<>0 then
    Result += '|HistoryDone';
  if (_rawEventFlags and kFSEventStreamEventFlagMount)<>0 then
    Result += '|Mount';
  if (_rawEventFlags and kFSEventStreamEventFlagUnmount)<>0 then
    Result += '|Unmount';
  if (_rawEventFlags and kFSEventStreamEventFlagOwnEvent)<>0 then
    Result += '|OwnEvent';
  if (_rawEventFlags and kFSEventStreamEventFlagItemCloned)<>0 then
    Result += '|Cloned';

  if (_rawEventFlags and $FF800000)<>0 then
    Result:= '|*UnkownFlags:' + IntToHex(_rawEventFlags) + '*' + Result;

  if Result.IsEmpty then
    Result:= '*NoneFlag*'
  else
    Result:= Result.TrimLeft( '|' );
end;

// Note: try to avoid string copy
function isMatchWatchPath(
  const internalEvent:TInternalEvent;
  const watchPath:String;
  const watchSubtree:Boolean ): Boolean;
var
  fullPath: String;
  fullPathDeep: Integer;
  watchPathDeep: Integer;
begin
  fullPath:= internalEvent.path;;

  // detect if fullPath=watchPath
  if (internalEvent.flags and (kFSEventStreamEventFlagItemIsDir or kFSEventStreamEventFlagRootChanged)) <> 0 then
  begin
    Result:= watchPath.Equals( fullPath );
    if Result then exit;  // fullPath=watchPath, matched
  end;

  // detect if fullPath startsWith watchPath
  Result:= fullPath.StartsWith(watchPath);
  if watchSubtree then exit;

  // not watchSubtree
  // not startsWith watchPath, not match
  if not Result then exit;

  // not watchSubtree, and startsWith watchPath
  // detect if fullPath and watchPath in the same level
  fullPathDeep:= fullPath.CountChar(PathDelim);
  if watchPath = PathDelim then
    watchPathDeep:= 1
  else
    watchPathDeep:= watchPath.CountChar(PathDelim)+1;
  Result:= fullPathDeep=watchPathDeep;
end;

function TInternalEvent.deepCopy(): TInternalEvent;
begin
  Result:= TInternalEvent.Create;
  Result.path:= self.path;
  Result.renamedPath:= self.renamedPath;
  Result.flags:= self.flags;
  Result.iNode:= self.iNode;
end;

function TDarwinFSWatchEventSession.deepCopy(): TDarwinFSWatchEventSession;
var
  list: TObjectList;
  i: Integer;
begin
  list:= TObjectList.Create;
  for i:=0 to count-1 do
  begin
    list.Add( Items[i].deepCopy() );
  end;

  Result:= TDarwinFSWatchEventSession.create;
  Result._list:= list;
end;

constructor TDarwinFSWatchEventSession.create();
begin
  Inherited;
end;

constructor TDarwinFSWatchEventSession.create( const amount:size_t; eventPaths:CFArrayRef; flags:FSEventStreamEventFlagsPtr );
var
  i: size_t;
  event: TInternalEvent;
  infoDict: CFDictionaryRef;
  nsPath: NSString;
  nsNode: CFNumberRef;
begin
  _list:= TObjectList.Create;
  for i:=0 to amount-1 do
  begin
    event:= TInternalEvent.Create;

    if isFlagUseExtendedDataSupported then
    begin
      infoDict:= CFArrayGetValueAtIndex( eventPaths, i );
      nsPath:= CFDictionaryGetValue( infoDict, kFSEventStreamEventExtendedDataPathKey );
      nsNode:= CFDictionaryGetValue( infoDict, kFSEventStreamEventExtendedFileIDKey );
      if Assigned(nsNode) then
        CFNumberGetValue( nsNode, kCFNumberLongLongType, @(event.iNode) );
    end else begin
      nsPath:= CFArrayGetValueAtIndex( eventPaths, i );
    end;

    event.path:= nsPath.UTF8String;
    event.flags:= flags^;
    _list.Add( event );

    inc(flags);
  end;
end;

destructor TDarwinFSWatchEventSession.destroy;
begin
  FreeAndNil( _list );
end;

function TDarwinFSWatchEventSession.count: Integer;
begin
  Result:= _list.Count;
end;

function TDarwinFSWatchEventSession.getItem( index:Integer ): TInternalEvent;
begin
  Result:= TInternalEvent( _list[index] );
end;

function TDarwinFSWatchEventSession.isRenamed( event:TInternalEvent ): Boolean;
begin
  Result:= event.flags
       and (kFSEventStreamEventFlagItemRenamed or kFSEventStreamEventFlagItemCreated or kFSEventStreamEventFlagItemRemoved)
         = kFSEventStreamEventFlagItemRenamed;
end;

procedure TDarwinFSWatchEventSession.adjustRenamedEventIfNecessary( index:Integer );
var
  currentEvent: TInternalEvent;
  nextEvent: TInternalEvent;
  i: Integer;
begin
  currentEvent:= Items[index];
  if not isRenamed(currentEvent)
    then exit;

  // find all related Renamed Event, and try to build a complete Renamed Event with NewPath
  if (currentEvent.iNode<>0) and isFlagUseExtendedDataSupported then
  begin
    i:= index + 1;
    while i < count do
    begin
      nextEvent:= Items[i];
      if isRenamed(nextEvent) and (nextEvent.iNode=currentEvent.iNode) then begin
        if currentEvent.path<>nextEvent.path then currentEvent.renamedPath:= nextEvent.path;
        _list.Delete( i );
      end else begin
        inc( i );
      end;
    end;
  end;

  // got the complete Renamed Event, then exit
  if not currentEvent.renamedPath.IsEmpty then
    exit;

  // got the incomplete Renamed Event, change to Created or Removed Event
  currentEvent.flags:= currentEvent.flags and (not kFSEventStreamEventFlagItemRenamed);
  if FpAccess(currentEvent.path, F_OK) = 0 then begin
    currentEvent.flags:= currentEvent.flags or kFSEventStreamEventFlagItemCreated;
  end else begin
    currentEvent.flags:= currentEvent.flags or kFSEventStreamEventFlagItemRemoved;
  end;
end;

procedure TDarwinFSWatchEventSession.adjustSymlinkIfNecessary( index:Integer; watchPath:String; watchRealPath:String );
var
  currentEvent: TInternalEvent;
begin
  if watchPath=watchRealPath then exit;
  currentEvent:= Items[index];
  currentEvent.path:= watchPath + currentEvent.path.Substring(watchRealPath.Length);

  if currentEvent.renamedPath.IsEmpty then exit;
  if not currentEvent.renamedPath.StartsWith(watchRealPath) then exit;
  currentEvent.renamedPath:= watchPath + currentEvent.renamedPath.Substring(watchRealPath.Length);
end;

constructor TDarwinFSWatcher.create( const callback:TDarwinFSWatchCallBack; const latency:Integer );
begin
  Inherited Create;
  _watchPaths:= NSMutableArray.alloc.initWithCapacity( 16 );
  _watchRealPaths:= NSMutableArray.alloc.initWithCapacity( 16 );

  _callback:= callback;
  _latency:= latency;
  _streamContext.info:= self;
  _lastEventId:= FSEventStreamEventId(kFSEventStreamEventIdSinceNow);

  _lock:= NSLock.new;
end;

destructor TDarwinFSWatcher.destroy;
begin
  _lock.release;
  _watchPaths.release;
  _watchPaths:= nil;
  _watchRealPaths.release;
  _watchRealPaths:= nil;
  Inherited;
end;

procedure cdeclFSEventsCallback(
  streamRef: ConstFSEventStreamRef;
  clientCallBackInfo: UnivPtr;
  numEvents: size_t;
  eventPaths: UnivPtr;
  eventFlags: FSEventStreamEventFlagsPtr;
  {%H-}eventIds: FSEventStreamEventIdPtr ); cdecl;
var
  pool: NSAutoReleasePool;
  watcher: TDarwinFSWatcher absolute clientCallBackInfo;
  session: TDarwinFSWatchEventSession;
  latest: FSEventStreamEventId;
begin
  if streamRef <> watcher._stream then Exit;
  pool:= NSAutoreleasePool.alloc.init;
  try
    session:= TDarwinFSWatchEventSession.create(numEvents, eventPaths, eventFlags);
    watcher.handleEvents(session);
    // An old stream cannot acknowledge events for newly requested paths.
    latest:= FSEventStreamGetLatestEventId(streamRef);
    watcher._lock.lock;
    try
      if (latest <> 0) and watcher._watchPaths.isEqualToArray(watcher._streamPaths) then
        watcher._lastEventId:= latest;
    finally
      watcher._lock.unlock;
    end;
  finally
    pool.release;
  end;
end;

procedure TDarwinFSWatcher.setWatchSubtree(value: Boolean);
begin
  _lock.lock;
  try
    _watchSubtree:= value;
  finally
    _lock.unlock;
  end;
end;

procedure TDarwinFSWatcher.handleEvents( const originalSession:TDarwinFSWatchEventSession );
var
  tempWatchPaths: NSArray;
  tempWatchRealPaths: NSArray;
  watchPath: String;
  watchRealPath: String;
  event: TInternalEvent;
  pathIndex: Integer;
  i: Integer;
  session: TDarwinFSWatchEventSession;
  currentWatchSubtree: Boolean;
begin
  tempWatchPaths:= nil;
  tempWatchRealPaths:= nil;
  try
    _lock.lock;
    try
      currentWatchSubtree:= _watchSubtree;
      tempWatchPaths:= _watchPaths.copy;
      tempWatchRealPaths:= _watchRealPaths.copy;
    finally
      _lock.unlock;
    end;

    if tempWatchPaths.count=0 then
    begin
      originalSession.Free;
      exit;
    end;

    for pathIndex:=0 to tempWatchPaths.count-1 do
    begin
      watchPath:= NSString(tempWatchPaths.objectAtIndex(pathIndex)).UTF8String;
      watchRealPath:= NSString(tempWatchRealPaths.objectAtIndex(pathIndex)).UTF8String;
      if pathIndex=tempWatchPaths.count-1 then
        session:= originalSession
      else
        session:= originalSession.deepCopy();
      i:= 0;
      while i < session.count do
      begin
        event:= session[i];
        if isMatchWatchPath(event, watchRealPath, currentWatchSubtree) then
        begin
          session.adjustRenamedEventIfNecessary( i );
          session.adjustSymlinkIfNecessary( i, watchPath, watchRealPath );
          doCallback( watchPath, event );
        end;
        inc( i );
      end;
      session.Free;
    end;
  finally
    tempWatchPaths.Release;
    tempWatchRealPaths.Release;
  end;
end;

procedure TDarwinFSWatcher.doCallback( const watchPath:String; const internalEvent:TInternalEvent );
var
  event: TDarwinFSWatchEvent;
begin
  event:= TDarwinFSWatchEvent.create( watchPath, internalEvent );
  try
    _callback(event);
  finally
    event.Free;
  end;
end;

procedure TDarwinFSWatcher.closeStream;
var
  stream: FSEventStreamRef;
begin
  stream:= _stream;
  if not Assigned(stream) then Exit;
  _stream:= nil;
  FSEventStreamStop(stream);
  FSEventStreamInvalidate(stream);
  FSEventStreamRelease(stream);
  _streamPaths.release;
  _streamPaths:= nil;
end;

function TDarwinFSWatcher.updateStream(const paths: NSArray): Boolean;
var
  stream: FSEventStreamRef;
begin
  if Assigned(_streamPaths) and paths.isEqualToArray(_streamPaths) then Exit(True);
  closeStream;
  if paths.count = 0 then Exit(True);

  // Even fetching the current event ID can block in fseventsd. Seed the
  // cursor here and keep it across temporary gaps between subscriptions.
  if _lastEventId = FSEventStreamEventId(kFSEventStreamEventIdSinceNow) then
  begin
    _lastEventId:= FSEventsGetCurrentEventId();
    if _lastEventId = 0 then
      _lastEventId:= FSEventStreamEventId(kFSEventStreamEventIdSinceNow);
  end;
  stream:= FSEventStreamCreate(nil, @cdeclFSEventsCallback, @_streamContext,
              CFArrayRef(paths), _lastEventId, _latency / 1000, CREATE_FLAGS);
  if not Assigned(stream) then Exit(False);
  FSEventStreamScheduleWithRunLoop(stream, _runLoop, kCFRunLoopDefaultMode);
  if not FSEventStreamStart(stream) then
  begin
    FSEventStreamInvalidate(stream);
    FSEventStreamRelease(stream);
    Exit(False);
  end;
  _stream:= stream;
  _streamPaths:= paths.retain;
  Result:= True;
end;

// A signal posted during stream setup remains pending until the run
// loop runs. Stop this iteration so the owner can take a fresh snapshot.
procedure pathsChanged({%H-}info: UnivPtr); mwpascal;
begin
  CFRunLoopStop(CFRunLoopGetCurrent);
end;

procedure TDarwinFSWatcher.wakeLocked;
begin
  if not Assigned(_wakeSource) then Exit;
  CFRunLoopSourceSignal(_wakeSource);
  CFRunLoopWakeUp(_runLoop);
end;

procedure TDarwinFSWatcher.start;
var
  context: CFRunLoopSourceContext;
  source: CFRunLoopSourceRef;
  pool: NSAutoreleasePool;
  paths: NSArray;
  updated: Boolean;
begin
  FillChar(context, SizeOf(context), 0);
  context.perform:= @pathsChanged;
  source:= CFRunLoopSourceCreate(nil, 0, context);
  if not Assigned(source) then Exit;
  CFRunLoopAddSource(CFRunLoopGetCurrent, source, kCFRunLoopDefaultMode);
  try
    _lock.lock;
    try
      _runLoop:= CFRunLoopGetCurrent;
      _wakeSource:= source;
    finally
      _lock.unlock;
    end;

    while True do
    begin
      pool:= NSAutoreleasePool.alloc.init;
      try
        _lock.lock;
        try
          if _stopping then Break;
          paths:= _watchPaths.copy;
        finally
          _lock.unlock;
        end;
        try
          updated:= updateStream(paths);
        finally
          paths.release;
        end;
        if updated then
          CFRunLoopRun
        else
          // Retry a failed registration, still waking immediately on changes.
          CFRunLoopRunInMode(kCFRunLoopDefaultMode, 1.0, False);
      finally
        pool.release;
      end;
    end;
  finally
    _lock.lock;
    try
      _wakeSource:= nil;
      _runLoop:= nil;
    finally
      _lock.unlock;
    end;
    closeStream;
    CFRunLoopSourceInvalidate(source);
    CFRelease(source);
  end;
end;

procedure TDarwinFSWatcher.terminate;
begin
  // The owning TThread joins outside the path lock, even at early shutdown.
  _lock.lock;
  try
    _stopping:= True;
    wakeLocked;
  finally
    _lock.unlock;
  end;
end;

function realpath(__name:Pchar; __resolved:Pchar):Pchar;cdecl;external clib name 'realpath';

function toRealPath( path:String ): String;
var
  buf: array[0..PATH_MAX] of char;
  resolvedPath: pchar;
begin
  resolvedPath:= realpath( pchar(path), buf );
  if resolvedPath<>nil then
    Result:= resolvedPath
  else
    Result:= path;
end;

procedure TDarwinFSWatcher.addPath( path:String );
var
  nsPath: NSString;
  nsRealPath: NSString;
begin
  if path<>PathDelim then
    path:= ExcludeTrailingPathDelimiter(path);
  nsPath:= StringToNSString(path);
  nsRealPath:= StringToNSString(toRealPath(path));
  _lock.lock;
  try
    if _stopping or _watchPaths.containsObject(nsPath) then Exit;
    _watchPaths.addObject(nsPath);
    _watchRealPaths.addObject( nsRealPath );

    wakeLocked;
  finally
    _lock.unlock;
  end;
end;

procedure TDarwinFSWatcher.removePath( path:String );
var
  index: NSInteger;
  nsPath: NSString;
begin
  _lock.lock;
  try
    if path<>PathDelim then
      path:= ExcludeTrailingPathDelimiter(path);
    nsPath:= StringToNSString( path );

    index:= _watchPaths.indexOfObject( nsPath );
    if index = NSNotFound then exit;

    _watchPaths.removeObjectAtIndex( index );
    _watchRealPaths.removeObjectAtIndex( index );

    wakeLocked;
  finally
    _lock.unlock;
  end;
end;

procedure TDarwinFSWatcher.clearPath;
begin
  _lock.lock;
  try
    if _watchPaths.count = 0 then exit;
    _watchPaths.removeAllObjects;
    _watchRealPaths.removeAllObjects;
    wakeLocked;
  finally
    _lock.unlock;
  end;
end;

initialization
  kFSEventStreamEventExtendedDataPathKey:= CFSTR('path');
  kFSEventStreamEventExtendedFileIDKey:= CFSTR('fileID');
  isFlagUseExtendedDataSupported:= (NSAppKitVersionNumber>=NSAppKitVersionNumber10_13);

end.

