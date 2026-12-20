{
   Double Commander
   -------------------------------------------------------------------------
   Unix implementation of one-way IPC between 2 processes

   Copyright (C) 2015-2021 Alexander Koblov (alexx2000@mail.ru)

   Based on simpleipc.inc from Free Component Library.
   Copyright (c) 2005 by Michael Van Canneyt, member of
   the Free Pascal development team

   See the file COPYING.FPC.txt, included in this distribution,
   for details about the copyright.

   This program is distributed in the hope that it will be useful,
   but WITHOUT ANY WARRANTY; without even the implied warranty of
   MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.
}

unit uPipeServer;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils;

function GetPipeFileName(const FileName: String; Global : Boolean): String;

implementation

uses
  SimpleIPC, BaseUnix, uPollThread
{$IF DEFINED(DARWIN)}
  , uDarwinFile
{$ELSE}
  , uXdg
{$ENDIF}
  ;

ResourceString
  SErrFailedToCreatePipe = 'Failed to create named pipe: %s';
  SErrFailedToRemovePipe = 'Failed to remove named pipe: %s';

Type

  { TPipeServerComm }

  TPipeServerComm = Class(TIPCServerComm)
  Private
    FFileName: String;
    FStream: TFileStream;
  private
    procedure OwnerReadMessage;
    procedure Handler(Sender: TObject);
  Public
    Constructor Create(AOWner : TSimpleIPCServer); override;
    Procedure StartServer; override;
    Procedure StopServer; override;
    Function  PeekMessage(TimeOut : Integer) : Boolean; override;
    Procedure ReadMessage ; override;
    Function GetInstanceID : String;override;
    Property FileName : String Read FFileName;
    Property Stream : TFileStream Read FStream;
  end;

function GetPipeFileName(const FileName: String; Global : Boolean): String;
begin
{$IF DEFINED(DARWIN)}
  Result:= TDarwinFileUtil.getTempPath + FileName;
{$ELSEIF DEFINED(HAIKU)}
  Result:= IncludeTrailingBackslash(GetTempDir) + FileName;
{$ELSE}
  // FPC requires IPC pipes to be located under GetTempDir (see
  // packages/fcl-process/src/unix/simpleipc.inc). Use a private per-user
  // subdirectory there to keep the security properties of XDG_RUNTIME_DIR.
  Result:= IncludeTrailingPathDelimiter(ExpandFileName(GetTempDir)) +
           'doublecmd-' + IntToStr(fpGetUID) + PathDelim + FileName;
{$ENDIF}
  Result:= Result + '.pipe'
end;

{ TPipeServerComm }

procedure TPipeServerComm.OwnerReadMessage;
begin
{$IF FPC_FULLVERSION >= 30200}
  ReadMessage;
{$ENDIF}
  Owner.ReadMessage;
end;

procedure TPipeServerComm.Handler(Sender: TObject);
begin
  TThread.Synchronize(nil, @OwnerReadMessage);
end;

constructor TPipeServerComm.Create(AOWner: TSimpleIPCServer);
{$IF NOT DEFINED(DARWIN) AND NOT DEFINED(HAIKU)}
var
  Directory: String;
  Info: TStat;
{$ENDIF}
begin
  inherited Create(AOWner);
  FFileName:= Owner.ServerID;
  if not Owner.Global then
    FFileName:= FFileName + '-' + IntToStr(fpGetPID);
  if FFileName[1] <> '/' then
    FFileName:= GetPipeFileName(FFileName, Owner.Global);
{$IF NOT DEFINED(DARWIN) AND NOT DEFINED(HAIKU)}
  // Create and verify the private per-user pipe directory. Use lstat so that
  // a symlink planted in a shared temp directory is rejected.
  Directory:= ExtractFileDir(FFileName);
  if not DirectoryExists(Directory) then
    if fpMkDir(Directory, &700) <> 0 then
      raise EIPCError.CreateFmt(SErrFailedToCreatePipe, [FFileName]);
  if fpLStat(Directory, Info) <> 0 then
    raise EIPCError.CreateFmt(SErrFailedToCreatePipe, [FFileName]);
  if not fpS_ISDIR(Info.st_mode) or (Info.st_uid <> fpGetUID) then
    raise EIPCError.CreateFmt(SErrFailedToCreatePipe, [FFileName]);
  if ((Info.st_mode and $0FFF) <> &700) and (fpChmod(Directory, &700) <> 0) then
    raise EIPCError.CreateFmt(SErrFailedToCreatePipe, [FFileName]);
{$ENDIF}
end;

procedure TPipeServerComm.StartServer;

const
  PrivateRights = S_IRUSR or S_IWUSR;
  GlobalRights  = PrivateRights or S_IRGRP or S_IWGRP or S_IROTH or S_IWOTH;
  Rights : Array [Boolean] of Integer = (PrivateRights,GlobalRights);

begin
  If not FileExists(FFileName) then
    If (fpmkFifo(FFileName, &600)<>0) then
      DoError(SErrFailedToCreatePipe,[FFileName]);
  FStream:=TFileStream.Create(FFileName,fmOpenReadWrite+fmShareDenyNone,Rights[Owner.Global]);
  AddPoll(FStream.Handle, POLLIN, @Handler, False);
end;

procedure TPipeServerComm.StopServer;
begin
  RemovePoll(FStream.Handle);
  FreeAndNil(FStream);
  if Not DeleteFile(FFileName) then
    DoError(SErrFailedtoRemovePipe,[FFileName]);
end;

function TPipeServerComm.PeekMessage(TimeOut: Integer): Boolean;

Var
  FDS : TFDSet;

begin
  fpfd_zero(FDS);
  fpfd_set(FStream.Handle,FDS);
  Result:=fpSelect(FStream.Handle+1,@FDS,Nil,Nil,TimeOut)>0;
end;

procedure TPipeServerComm.ReadMessage;
var
  Hdr : TMsgHeader;
begin
  FStream.ReadBuffer(Hdr,SizeOf(Hdr));
  PushMessage(Hdr,FStream);
end;

function TPipeServerComm.GetInstanceID: String;
begin
  Result:=IntToStr(fpGetPID);
end;

initialization
  DefaultIPCServerClass:= TPipeServerComm;

end.
