{
   Double Commander
   -------------------------------------------------------------------------
   Folder listing with getattrlistbulk (macOS): the names and the stat fields
   of many entries in one system call, instead of readdir + lstat for each.

   This program is free software; you can redistribute it and/or modify
   it under the terms of the GNU General Public License as published by
   the Free Software Foundation; either version 2 of the License, or
   (at your option) any later version.
}

unit uDarwinBulkList;

{$mode objfpc}{$H+}
{$modeswitch nestedprocvars}

interface

uses
  uFindEx;

type
  TBulkListEntry = procedure(var SearchRec: TSearchRecEx) is nested;

{en
   Calls Entry for each entry of the folder Path (with a trailing delimiter),
   but "." and "..", with SearchRec filled as FindNextEx fills it (name, mode,
   size, the four times). False when the folder can't be listed this way
   (nothing was reported then): use FindFirstEx.
}
function BulkListFolder(const Path: String; Entry: TBulkListEntry): Boolean;

implementation

uses
  BaseUnix, DCUnix, DCBasicTypes, DCConvertEncoding;

const
  ATTR_BIT_MAP_COUNT = 5;
  ATTR_CMN_NAME = $00000001;
  ATTR_CMN_OBJTYPE = $00000008;
  ATTR_CMN_CRTIME = $00000200;
  ATTR_CMN_MODTIME = $00000400;
  ATTR_CMN_CHGTIME = $00000800;
  ATTR_CMN_ACCTIME = $00001000;
  ATTR_CMN_ACCESSMASK = $00020000;
  ATTR_CMN_ERROR = $20000000;
  ATTR_CMN_RETURNED_ATTRS = $80000000;
  ATTR_FILE_DATALENGTH = $00000200;

  // fsobj_type_t
  VREG = 1; VDIR = 2; VBLK = 3; VCHR = 4; VLNK = 5; VSOCK = 6; VFIFO = 7;

  BUFFER_SIZE = 256 * 1024;
  O_DIRECTORY = $00100000;

type
  TAttrList = record
    bitmapcount: UInt16;
    reserved: UInt16;
    commonattr: UInt32;
    volattr: UInt32;
    dirattr: UInt32;
    fileattr: UInt32;
    forkattr: UInt32;
  end;

  TAttributeSet = record
    commonattr: UInt32;
    volattr: UInt32;
    dirattr: UInt32;
    fileattr: UInt32;
    forkattr: UInt32;
  end;

  TAttrReference = record
    attr_dataoffset: Int32;
    attr_length: UInt32;
  end;

  TTimeSpec64 = record
    tv_sec: Int64;
    tv_nsec: Int64;
  end;

function getattrlistbulk(dirfd: cint; var attrList: TAttrList; attrBuf: Pointer;
  attrBufSize: csize_t; options: UInt64): cint; cdecl; external 'c';

function BulkListFolder(const Path: String; Entry: TBulkListEntry): Boolean;
var
  fd: cint;
  Buffer: PByte;
  Count, I: cint;
  AttrList: TAttrList;
  Cur, P: PByte;
  Len, Error, ObjType, AccessMask: UInt32;
  Got: TAttributeSet;
  Ref: TAttrReference;
  TS: TTimeSpec64;
  DataLength: Int64;
  Name: PAnsiChar;
  SearchRec: TSearchRecEx;
  First: Boolean = True;
begin
  Result:= False;
  fd:= fpOpen(PAnsiChar(CeUtf8ToSys(Path)), O_RDONLY or O_DIRECTORY);
  if fd < 0 then Exit;
  Buffer:= GetMem(BUFFER_SIZE);
  try
    FillChar(AttrList, SizeOf(AttrList), 0);
    AttrList.bitmapcount:= ATTR_BIT_MAP_COUNT;
    AttrList.commonattr:= ATTR_CMN_RETURNED_ATTRS or ATTR_CMN_NAME or ATTR_CMN_ERROR or
      ATTR_CMN_OBJTYPE or ATTR_CMN_CRTIME or ATTR_CMN_MODTIME or ATTR_CMN_CHGTIME or
      ATTR_CMN_ACCTIME or ATTR_CMN_ACCESSMASK;
    AttrList.fileattr:= ATTR_FILE_DATALENGTH;
    SearchRec:= Default(TSearchRecEx);
    repeat
      repeat
        Count:= getattrlistbulk(fd, AttrList, Buffer, BUFFER_SIZE, 0);
      until (Count >= 0) or (fpgeterrno <> ESysEINTR);
      // Not supported by this file system: FindFirstEx then
      if Count < 0 then
        Exit(not First);
      First:= False;
      Result:= True;
      Cur:= Buffer;
      for I:= 1 to Count do
      begin
        // An entry: its length, the attributes returned, then the values in
        // the order of their bits (the error first)
        Move(Cur^, Len, SizeOf(Len));
        P:= Cur + SizeOf(Len);
        Move(P^, Got, SizeOf(Got));
        Inc(P, SizeOf(Got));
        Error:= 0; Name:= nil; ObjType:= 0; AccessMask:= 0; DataLength:= 0;
        FillChar(SearchRec.FindData, SizeOf(SearchRec.FindData), 0);
        if Got.commonattr and ATTR_CMN_ERROR <> 0 then
        begin
          Move(P^, Error, SizeOf(Error));
          Inc(P, SizeOf(Error));
        end;
        if Got.commonattr and ATTR_CMN_NAME <> 0 then
        begin
          Move(P^, Ref, SizeOf(Ref));
          Name:= PAnsiChar(P + Ref.attr_dataoffset);
          Inc(P, SizeOf(Ref));
        end;
        if Got.commonattr and ATTR_CMN_OBJTYPE <> 0 then
        begin
          Move(P^, ObjType, SizeOf(ObjType));
          Inc(P, SizeOf(ObjType));
        end;
        with SearchRec.FindData do
        begin
          if Got.commonattr and ATTR_CMN_CRTIME <> 0 then
          begin
            Move(P^, TS, SizeOf(TS));
            Inc(P, SizeOf(TS));
            st_birthtime:= TS.tv_sec; st_birthtimensec:= TS.tv_nsec;
          end;
          if Got.commonattr and ATTR_CMN_MODTIME <> 0 then
          begin
            Move(P^, TS, SizeOf(TS));
            Inc(P, SizeOf(TS));
            st_mtime:= TS.tv_sec; st_mtimensec:= TS.tv_nsec;
          end;
          if Got.commonattr and ATTR_CMN_CHGTIME <> 0 then
          begin
            Move(P^, TS, SizeOf(TS));
            Inc(P, SizeOf(TS));
            st_ctime:= TS.tv_sec; st_ctimensec:= TS.tv_nsec;
          end;
          if Got.commonattr and ATTR_CMN_ACCTIME <> 0 then
          begin
            Move(P^, TS, SizeOf(TS));
            Inc(P, SizeOf(TS));
            st_atime:= TS.tv_sec; st_atimensec:= TS.tv_nsec;
          end;
        end;
        if Got.commonattr and ATTR_CMN_ACCESSMASK <> 0 then
        begin
          Move(P^, AccessMask, SizeOf(AccessMask));
          Inc(P, SizeOf(AccessMask));
        end;
        if Got.fileattr and ATTR_FILE_DATALENGTH <> 0 then
        begin
          Move(P^, DataLength, SizeOf(DataLength));
          Inc(P, SizeOf(DataLength));
        end;
        Inc(Cur, Len);

        if Name = nil then
          Continue;
        SearchRec.Name:= CeSysToUtf8(Name);
        if (SearchRec.Name = '.') or (SearchRec.Name = '..') then
          Continue;
        // An entry the bulk call could not read: as FindNextEx (lstat) would
        if (Error <> 0) or (Got.commonattr and ATTR_CMN_OBJTYPE = 0) then
        begin
          if DC_fpLStat(CeUtf8ToSys(Path + SearchRec.Name), SearchRec.FindData) < 0 then
            Continue;
        end
        else with SearchRec.FindData do
        begin
          st_mode:= AccessMask and $0FFF;
          case ObjType of
            VREG: st_mode:= st_mode or S_IFREG;
            VDIR: st_mode:= st_mode or S_IFDIR;
            VBLK: st_mode:= st_mode or S_IFBLK;
            VCHR: st_mode:= st_mode or S_IFCHR;
            VLNK: st_mode:= st_mode or S_IFLNK;
            VSOCK: st_mode:= st_mode or S_IFSOCK;
            VFIFO: st_mode:= st_mode or S_IFIFO;
          end;
          st_size:= DataLength;
        end;
        with SearchRec do
        begin
          if fpS_ISDIR(FindData.st_mode) then
            Size:= 0
          else
            Size:= Int64(FindData.st_size);
          Time:= DCBasicTypes.TFileTime(FindData.st_mtime);
          Attr:= DCBasicTypes.TFileAttrs(FindData.st_mode);
        end;
        Entry(SearchRec);
      end;
    until Count = 0;
  finally
    FreeMem(Buffer);
    fpClose(fd);
  end;
end;

end.
