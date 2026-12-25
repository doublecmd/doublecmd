library Base64Wcx;

uses
{$IFDEF UNIX}
  {$IFNDEF HEAPTRC}
  cmem,
  {$ENDIF}
  cthreads,
{$ENDIF}
  FPCAdds,
  SysUtils,
  Classes,
  Base64Func;

exports
  { Mandatory }
  OpenArchiveW,
  ReadHeaderExW,
  ProcessFileW,
  CloseArchive,
  SetChangeVolProcW,
  SetProcessDataProcW,
  { Optional }
  PackFilesW,
  GetPackerCaps,
  GetBackgroundFlags;

{$R *.res}

begin
end.

