unit uFileSystemUtil;

{$mode objfpc}{$H+}
{$if FPC_FULLVERSION >= 30300}
{$modeswitch arraytodynarray}
{$endif}

interface

uses
  Classes, SysUtils, uDescr, uLog, uGlobs, DCOSUtils,
  uFile,
  uFileSource,
  uFileSourceOperation,
  uFileSourceOperationOptions,
  uFileSourceOperationUI,
  uFileSourceCopyOperation,
  uFileSourceTreeBuilder;

  function ApplyRenameMask(FileSource: IFileSource; aFile: TFile; NameMask: String; ExtMask: String): String; overload;
  procedure FillAndCount(Files: TFiles;
                         CountDirs: Boolean;
                         ExcludeRootDir: Boolean;
                         out NewFiles: TFiles;
                         out FilesCount: Int64;
                         out FilesSize: Int64);
  function FileExistsMessage(const TargetName, SourceName: String;
                             SourceSize: Int64; SourceTime: TDateTime): String;

  function FileSetTime(const TargetName: String; const templateFile: TFile): Boolean;

type

  TUpdateStatisticsFunction = procedure(var NewStatistics: TFileSourceCopyOperationStatistics) of object;

  TFileSystemOperationTargetExistsResult =
    (fsoterNotExists, fsoterDeleted, fsoterAddToTarget, fsoterResume,
     fsoterSkip, fsoterRenamed);

  TFileSystemOperationHelperMode =
    (fsohmCopy, fsohmMove);

  TFileSystemOperationHelperCopyMode =
    (fsohcmDefault, fsohcmAppend, fsohcmResume);

  TFileSystemOperationHelperMoveOrCopy
    = function(SourceFile: TFile; TargetFileName: String;
               Mode: TFileSystemOperationHelperCopyMode): Boolean of object;

  { TFileSystemTreeBuilder }

  TFileSystemTreeBuilder = class(TFileSourceTreeBuilder)
  protected
    procedure AddLinkTarget(aFile: TFile; CurrentNode: TFileTreeNode); override;
    procedure AddFilesInDirectory(srcPath: String; CurrentNode: TFileTreeNode); override;
  end;

  { TFileSystemOperationHelper }

  TFileSystemOperationHelper = class
  private
    FOperationThread: TThread;
    FMode: TFileSystemOperationHelperMode;
    FBuffer: Pointer;
    FBufferSize: LongWord;
    FFileSource: IFileSource;
    FRootTargetPath: TStringArray;
    FRenameMask: String;
    FRenameNameMask, FRenameExtMask: String;
    FSetPropertyError: TFileSourceOperationOptionSetPropertyError;
    FStatistics: TFileSourceCopyOperationStatistics; // local copy of statistics
    FProcessComments: Boolean;
    FLogCaption: String;
    FRenamingFiles: Boolean;
    FRenamingRootDir: Boolean;
    FRootDir: TFile;
    FVerify,
    FReserveSpace,
    FCheckFreeSpace: Boolean;
    FSkipAllBigFiles: Boolean;
    FSkipAllCopyItSelf: Boolean;
{$IF DEFINED(UNIX)}
    FSkipAllSpecialFiles: Boolean;
{$ENDIF}
{$IF DEFINED(DARWIN)}
    FSkipAllSourceFileError: Boolean;
{$ENDIF}
    FSkipRenameError: Boolean;
    FSkipOpenForReadingError: Boolean;
    FSkipOpenForWritingError: Boolean;
    FSkipCreateSymLinkError: Boolean;
    FSkipReadError: Boolean;
    FSkipWriteError: Boolean;
    FSkipCopyError: Boolean;
    FAutoRenameItSelf: Boolean;
    FCorrectSymLinks: Boolean;
    FCopyAttributesOptions: TCopyAttributesOptions;
{$IF DEFINED(MSWINDOWS)}
    FMaxPathOption: TFileSourceOperationUIResponse;
{$ENDIF}
    FCopyOnWrite: TFileSourceOperationOptionGeneral;
    FDeleteFileOption: TFileSourceOperationUIResponse;
    FFileExistsOption: TFileSourceOperationOptionFileExists;
    FDirExistsOption: TFileSourceOperationOptionDirectoryExists;

{$IF DEFINED(LINUX)}
    FCache: record
      Device: QWord;
      DirtyLimit: Int64
    end;
{$ENDIF}

    FCurrentFile: TFile;
    FCurrentTargetFilePath: String;

    AskQuestion: TAskQuestionFunction;
    AbortOperation: TAbortOperationFunction;
    CheckOperationState: TCheckOperationStateFunction;
    UpdateStatistics: TUpdateStatisticsFunction;
    AppProcessMessages: TAppProcessMessagesFunction;
    ShowCompareFilesUI: TShowCompareFilesUIFunction;
    MoveOrCopy: TFileSystemOperationHelperMoveOrCopy;

    procedure ShowError(sMessage: String);
    procedure LogMessage(sMessage: String; logOptions: TLogOptions; logMsgType: TLogMsgType);

    function DeleteFile(SourceFile: TFile): Boolean;
    function CheckFileHash(const FileName, Hash: String; Size: Int64): Boolean;
    function CompareFiles(const FileName1, FileName2: String; Size: Int64): Boolean;
    function CopyFile(SourceFile: TFile; TargetFileName: String; Mode: TFileSystemOperationHelperCopyMode): Boolean;
    function MoveFile(SourceFile: TFile; TargetFileName: String; Mode: TFileSystemOperationHelperCopyMode): Boolean;
    procedure CopyProperties(SourceFile: TFile; TargetFileName: String);

    function ProcessNode(aFileTreeNode: TFileTreeNode; CurrentTargetPath: String): Boolean;
    function ProcessDirectory(aNode: TFileTreeNode; AbsoluteTargetFileName: String; ADescription: TDescription): Boolean;
    function ProcessLink(aNode: TFileTreeNode; AbsoluteTargetFileName: String; ADescription: TDescription): Boolean;
    function ProcessFile(aNode: TFileTreeNode; AbsoluteTargetFileName: String): Boolean;
    function PrepareSourceFile(SourceFile: TFile): Boolean;

    function TargetExists(aNode: TFileTreeNode; var AbsoluteTargetFileName: String)
                 : TFileSystemOperationTargetExistsResult;
    function DirExists(aFile: TFile;
                       AbsoluteTargetFileName: String;
                       AllowCopyInto: Boolean;
                       AllowDelete: Boolean): TFileSourceOperationOptionDirectoryExists;
    procedure QuestionActionHandler(Action: TFileSourceOperationUIAction);
    function FileExists(aFile: TFile;
                        var AbsoluteTargetFileName: String;
                        AllowAppend: Boolean): TFileSourceOperationOptionFileExists;

    procedure SkipStatistics(aNode: TFileTreeNode);
    procedure CountStatistics(aNode: TFileTreeNode);

  public
    constructor Create(AskQuestionFunction: TAskQuestionFunction;
                       AbortOperationFunction: TAbortOperationFunction;
                       AppProcessMessagesFunction: TAppProcessMessagesFunction;
                       CheckOperationStateFunction: TCheckOperationStateFunction;
                       UpdateStatisticsFunction: TUpdateStatisticsFunction;
                       ShowCompareFilesUIFunction: TShowCompareFilesUIFunction;

                       OperationThread: TThread;
                       Mode: TFileSystemOperationHelperMode;
                       FileSource: IFileSource;
                       TargetPath: String;
                       StartingStatistics: TFileSourceCopyOperationStatistics);
    destructor Destroy; override;

    procedure Initialize;

    procedure ProcessTree(aFileTree: TFileTree);

    property Verify: Boolean read FVerify write FVerify;
    property CopyOnWrite: TFileSourceOperationOptionGeneral read FCopyOnWrite write FCopyOnWrite;
    property FileExistsOption: TFileSourceOperationOptionFileExists read FFileExistsOption write FFileExistsOption;
    property DirExistsOption: TFileSourceOperationOptionDirectoryExists read FDirExistsOption write FDirExistsOption;
    property CheckFreeSpace: Boolean read FCheckFreeSpace write FCheckFreeSpace;
    property ReserveSpace: Boolean read FReserveSpace write FReserveSpace;
    property SetPropertyError: TFileSourceOperationOptionSetPropertyError read FSetPropertyError write FSetPropertyError;
    property SkipAllBigFiles: Boolean read FSkipAllBigFiles write FSkipAllBigFiles;
    property AutoRenameItSelf: Boolean read FAutoRenameItSelf write FAutoRenameItSelf;
    property CopyAttributesOptions: TCopyAttributesOptions read FCopyAttributesOptions write FCopyAttributesOptions;
    property CorrectSymLinks: Boolean read FCorrectSymLinks write FCorrectSymLinks;
    property RenameMask: String read FRenameMask write FRenameMask;
  end;

implementation

uses
  uDebug, uDCUtils, uOSUtils, DCStrUtils, FileUtil, uFindEx, DCClassesUtf8, uFileProcs, uLng,
  DCBasicTypes, uFileSystemFileSource, uFileProperty, uAdministrator,
  StrUtils, DCDateTimeUtils, uShowMsg, Forms, LazUTF8, uHash, uFileCopyEx, SysConst,
  Math, DateUtils
{$IFDEF UNIX}
  , BaseUnix, Unix, DCUnix
{$ENDIF}
{$IFDEF DARWIN}
  , DCDarwin, uDarwinMaterialize
{$ENDIF}
{$IFDEF MSWINDOWS}
  , LCLStrConsts
{$ENDIF}
  ;

const
  HASH_TYPE = HASH_BEST;

function ApplyRenameMask(FileSource: IFileSource; aFile: TFile; NameMask: String; ExtMask: String): String; overload;
var
  filename: String;
begin
  filename:= FileSource.GetFileName( aFile );
  // Only change name for files.
  if aFile.IsDirectory or aFile.IsLinkToDirectory then
    Result := filename
  else
    Result := ApplyRenameMask(filename, NameMask, ExtMask);
end;

procedure FillAndCount(Files: TFiles; CountDirs: Boolean; ExcludeRootDir: Boolean;
  out NewFiles: TFiles; out FilesCount: Int64; out FilesSize: Int64);

  procedure FillAndCountRec(const srcPath: String);
  var
    sr: TSearchRecEx;
    aFile: TFile;
  begin
    if FindFirstUAC(srcPath + '*', 0, sr) = 0 then
    begin
      repeat
        if (sr.Name='.') or (sr.Name='..') then Continue;
        aFile := TFileSystemFileSource.CreateFile(srcPath, @sr);

        NewFiles.Add(aFile);
        if aFile.IsLink then
        begin
        end
        else if aFile.IsDirectory then
        begin
          if CountDirs then
            Inc(FilesCount);
          FillAndCountRec(srcPath + sr.Name + DirectorySeparator); // go down to directory
        end
        else
        begin
          FilesSize:= FilesSize + aFile.Size;
          Inc(FilesCount);
        end;
      until FindNextUAC(sr) <> 0;
    end;

    FindCloseUAC(sr);
  end;

var
  i: Integer;
  aFile: TFile;
  aFindData: TFileAttributeData;
begin
  FilesCount:= 0;
  FilesSize:= 0;

  if ExcludeRootDir then
  begin
    if Files.Count <> 1 then
      raise Exception.Create('Only a single directory can be set with ExcludeRootDir=True');
    NewFiles := TFiles.Create(Files[0].FullPath);
    FillAndCountRec( IncludeTrailingPathDelimiter(Files[0].FullPath) );
  end
  else
  begin
    NewFiles := TFiles.Create(Files.Path);
    for i := 0 to Files.Count - 1 do
    begin
      aFile := Files[i];

      // Update file attributes
      if FileGetAttrUAC(aFile.FullPath, aFindData) then
      begin
        aFile.Size:= aFindData.Size;
        {
          it can't just set the attribute value, it should set the entire attribute
          because the attribute type may have changed as well.

          eg. copying a folder from one MultiArchive/7z to another MultiArchive/7z
          requires an  intermediate temporary folder. on Unix-like system,
          aFile.Attributes is TNtfsFileAttributesProperty in MultiArchive/7z,
          but TUnixFileAttributesProperty in the temporary folder.
        }
        aFile.Properties[fpAttributes]:= TFileAttributesProperty.CreateOSAttributes(aFindData.Attr);
        aFile.ModificationTime:= FileTimeToDateTime(aFindData.LastWriteTime);
      end;

      NewFiles.Add(aFile.Clone);

      if aFile.IsLink then
      begin
      end
      else if aFile.IsDirectory then
      begin
        if CountDirs then
          Inc(FilesCount);
        FillAndCountRec( IncludeTrailingPathDelimiter(aFile.FullPath) );  // recursive browse child dir
      end
      else
      begin
        Inc(FilesCount);
        FilesSize:= FilesSize + aFile.Size; // in first level we know file size -> use it
      end;
    end;
  end;
end;

function FileExistsMessage(const TargetName, SourceName: String;
                           SourceSize: Int64; SourceTime: TDateTime): String;
var
  ASize: String;
  TargetInfo: TFileAttributeData;
begin
  Result:= rsMsgFileExistsOverwrite + LineEnding + WrapTextSimple(TargetName, 100) + LineEnding;
  if FileGetAttrUAC(TargetName, TargetInfo) then
  begin
    Result:= Result + Format(rsMsgFileExistsFileInfo, [IntToStrTS(TargetInfo.Size),
                             DateTimeToStr(FileTimeToDateTime(TargetInfo.LastWriteTime))]) + LineEnding;
  end;
  if (SourceSize < 0) then
    ASize:= '?'
  else begin
    ASize:= IntToStrTS(SourceSize);
  end;
  Result:= Result + LineEnding + rsMsgFileExistsWithFile + LineEnding + WrapTextSimple(SourceName, 100) + LineEnding +
           Format(rsMsgFileExistsFileInfo, [ASize, DateTimeToStr(SourceTime)]);
end;

function FileSetTime(const TargetName: String; const templateFile: TFile): Boolean;
var
  modificationTime: DCBasicTypes.TFileTimeEx;
  creationTime    : DCBasicTypes.TFileTimeEx;
  lastAccessTime  : DCBasicTypes.TFileTimeEx;

  function getTime(const timePropType: TFilePropertyType): DCBasicTypes.TFileTimeEx;
  var
    timeProperty: TFileDateTimeProperty;
  begin
    Result:= TFileTimeExNull;
    if NOT (timePropType in templateFile.AssignedProperties) then
      Exit;
    timeProperty:= TFileDateTimeProperty(templateFile.Properties[timePropType]);
    if NOT timeProperty.IsValid then
      Exit;
    Result:= DateTimeToFileTimeEx(timeProperty.Value);
  end;

begin
  modificationTime:= getTime(fpModificationTime);
  creationTime:= getTime(fpCreationTime);
  lastAccessTime:= getTime(fpLastAccessTime);
  Result:= mbFileSetTimeEx(TargetName, modificationTime, creationTime, lastAccessTime);
end;

function FileCopyProgress(TotalBytes, DoneBytes: Int64; UserData: Pointer): LongBool;
var
  Helper: TFileSystemOperationHelper absolute UserData;
begin
  with Helper do
  begin
    FStatistics.DoneBytes+= (DoneBytes - FStatistics.CurrentFileDoneBytes);

    // File has alternate data streams
    if TotalBytes > FStatistics.CurrentFileTotalBytes then
    begin
      FStatistics.TotalBytes+= (TotalBytes - FStatistics.CurrentFileTotalBytes);
      FStatistics.CurrentFileTotalBytes:= TotalBytes;
    end;

    FStatistics.CurrentFileDoneBytes:= DoneBytes;
    UpdateStatistics(FStatistics);
    try
      CheckOperationState;
    except
      on E: EFileSourceOperationAborting do
        Exit(False);
    end;
  end;
  Result:= True;
end;

// ----------------------------------------------------------------------------

procedure TFileSystemTreeBuilder.AddLinkTarget(aFile: TFile; CurrentNode: TFileTreeNode);
var
  LinkedFilePath: String;
  LinkedFile: TFile = nil;
  AddedNode: TFileTreeNode;
  AddedIndex: Integer;
begin
  LinkedFilePath := mbReadAllLinks(aFile.FullPath);
  if (LinkedFilePath <> '') and not (aFile.IsLinkToDirectory and IsInPath(LinkedFilePath, aFile.FullPath, True, True)) then
  begin
    try
      LinkedFile := TFileSystemFileSource.CreateFileFromFile(LinkedFilePath);

      // Add link to current node.
      AddedIndex := CurrentNode.AddSubNode(aFile);
      AddedNode := CurrentNode.SubNodes[AddedIndex];
      AddedNode.Data := TFileTreeNodeData.Create(FRecursive);
      (CurrentNode.Data as TFileTreeNodeData).SubnodesHaveLinks := True;

      // Then add linked file/directory as a subnode of the link.
      AddItem(LinkedFile, AddedNode);

    except
      on EFileNotFound do
        begin
          // Link target doesn't exist - add symlink instead of target (or ask user).
          AddLink(aFile, CurrentNode);
        end;
    end;
  end
  else
  begin
    // error - cannot follow symlink - adding symlink instead of target (or ask user)
    AddLink(aFile, CurrentNode);
  end;
end;

procedure TFileSystemTreeBuilder.AddFilesInDirectory(
              srcPath: String;
              CurrentNode: TFileTreeNode);
var
  sr: TSearchRecEx;
  aFile: TFile;
begin
  if FindFirstUAC(srcPath + '*', 0, sr) = 0 then
  begin
    repeat
      if (sr.Name = '.') or (sr.Name = '..') then Continue;

      aFile := TFileSystemFileSource.CreateFile(srcPath, @sr);
      AddItem(aFile, CurrentNode);
    until FindNextUAC(sr) <> 0;
  end;

  FindCloseUAC(sr);
end;

// ----------------------------------------------------------------------------

constructor TFileSystemOperationHelper.Create(
  AskQuestionFunction: TAskQuestionFunction;
  AbortOperationFunction: TAbortOperationFunction;
  AppProcessMessagesFunction: TAppProcessMessagesFunction;
  CheckOperationStateFunction: TCheckOperationStateFunction;
  UpdateStatisticsFunction: TUpdateStatisticsFunction;
  ShowCompareFilesUIFunction: TShowCompareFilesUIFunction;
  OperationThread: TThread; Mode: TFileSystemOperationHelperMode;
  FileSource: IFileSource;
  TargetPath: String; StartingStatistics: TFileSourceCopyOperationStatistics);
begin
  AskQuestion := AskQuestionFunction;
  AbortOperation := AbortOperationFunction;
  AppProcessMessages := AppProcessMessagesFunction;
  CheckOperationState := CheckOperationStateFunction;
  UpdateStatistics := UpdateStatisticsFunction;
  ShowCompareFilesUI := ShowCompareFilesUIFunction;

  FOperationThread := OperationThread;
  FMode := Mode;

  FBufferSize := gCopyBlockSize;
  GetMem(FBuffer, FBufferSize);

  FCheckFreeSpace := True;
  FSkipAllBigFiles := False;
  FSkipReadError := False;
  FSkipWriteError := False;
  FProcessComments := gProcessComments;
  FCopyAttributesOptions := CopyAttributesOptionCopyAll;
  FFileExistsOption := fsoofeNone;
  FDirExistsOption := fsoodeNone;
  FSetPropertyError := fsoospeNone;
  FRootTargetPath := TargetPath.Split([#0], TStringSplitOptions.ExcludeEmpty);
  FFileSource := FileSource;
  FRenameMask := '';
  FStatistics := StartingStatistics;
  FRenamingFiles := False;
  FRenamingRootDir := False;
  FRootDir := nil;

  case FMode of
    fsohmCopy:
      begin
        MoveOrCopy := @CopyFile;
        FLogCaption := rsMsgLogCopy;
      end;
    fsohmMove:
      begin
        MoveOrCopy := @MoveFile;
        FLogCaption := rsMsgLogMove;
      end;
    else
      raise Exception.Create('Invalid operation mode');
  end;

  inherited Create;
end;

destructor TFileSystemOperationHelper.Destroy;
begin
  inherited Destroy;

  if Assigned(FBuffer) then
  begin
    FreeMem(FBuffer);
    FBuffer := nil;
  end;
end;

procedure TFileSystemOperationHelper.Initialize;
begin
  SplitFileMask(FRenameMask, FRenameNameMask, FRenameExtMask);
end;

procedure TFileSystemOperationHelper.ProcessTree(aFileTree: TFileTree);
var
  aFile: TFile;
  APath: String;
begin
  FRenamingFiles := (FRenameMask <> '*.*') and (FRenameMask <> '');

  // If there is a single root dir and rename mask doesn't have wildcards
  // treat is as a rename of the root dir.
  if (aFileTree.SubNodesCount = 1) and FRenamingFiles then
  begin
    aFile := aFileTree.SubNodes[0].TheFile;
    if (aFile.IsDirectory or aFile.IsLinkToDirectory) and
       not ContainsWildcards(FRenameMask) then
    begin
      FRenamingFiles := False;
      FRenamingRootDir := True;
      FRootDir := aFile;
    end;
  end;

  if Length(FRootTargetPath) > 1 then
  begin
    with FStatistics do
    begin
      TotalFiles:= TotalFiles * Length(FRootTargetPath);
      TotalBytes:= TotalBytes * Length(FRootTargetPath);
    end;
    UpdateStatistics(FStatistics);
  end;

  for APath in FRootTargetPath do
  begin
    // Create destination path if it doesn't exist.
    if not DirectoryExistsUAC(APath) then
      if not ForceDirectoriesUAC(APath) then
        Exit; // do error

    ProcessNode(aFileTree, APath);
  end;
end;

// ----------------------------------------------------------------------------

function TFileSystemOperationHelper.CopyFile(
           SourceFile: TFile;
           TargetFileName: String;
           Mode: TFileSystemOperationHelperCopyMode): Boolean;
var
  SourceFileStream, TargetFileStream: TFileStreamUAC;
  iTotalDiskSize, iFreeDiskSize: Int64;
  bRetryRead, bRetryWrite: Boolean;
  BytesRead, BytesToRead, BytesToWrite,
  BytesWrittenTry, BytesWritten: Int64;
  TotalBytesToRead: Int64 = 0;
  NewPos: Int64;
  Hash: String;
  Options: UInt32;
  Context: THashContext;
  bDeleteFile: Boolean = False;
{$IFDEF LINUX}
  Sbfs: TStatFS;
  Info: BaseUnix.Stat;
{$ENDIF}

  procedure OpenSourceFile;
  var
    bRetry: Boolean = True;
  begin
    while bRetry do
    begin
      bRetry := False;
      SourceFileStream.Free; // In case stream was created but 'while' loop run again
      try
        SourceFileStream := TFileStreamUAC.Create(SourceFile.FullPath, fmOpenRead or fmShareDenyNone);
      except
        on EFOpenError do
          begin
            if not FSkipOpenForReadingError then
            begin
              case AskQuestion(rsMsgErrEOpen + ': ' + SourceFile.FullPath, '',
                               [fsourRetry, fsourSkip, fsourSkipAll, fsourAbort],
                               fsourRetry, fsourSkip) of
                fsourRetry:
                  bRetry := True;
                fsourAbort:
                  AbortOperation;
                fsourSkip: ; // Do nothing
                fsourSkipAll:
                  FSkipOpenForReadingError := True;
              end;
            end;
          end;
      end;
    end;
    if not Assigned(SourceFileStream) and (log_errors in gLogOptions) then
      logWrite(FOperationThread, rsMsgLogError + rsMsgErrEOpen + ': ' + SourceFile.FullPath, lmtError, True);
  end;

  procedure OpenTargetFile;
    function GetMsgByMode: String;
    begin
      if Mode in [fsohcmAppend, fsohcmResume] then
        Result := rsMsgErrEOpen
      else
        Result := rsMsgErrECreate;
    end;
    function HandleError: Boolean;
    begin
      Result := False;
      if not FSkipOpenForWritingError then
      begin
        case AskQuestion(GetMsgByMode + ': ' + TargetFileName, '',
                         [fsourRetry, fsourSkip, fsourSkipAll, fsourAbort],
                         fsourRetry, fsourSkip) of
          fsourRetry:
            Result := True;
          fsourAbort:
            AbortOperation;
          fsourSkip: ; // Do nothing
          fsourSkipAll:
            FSkipOpenForWritingError := True;
        end;
      end;
    end;
  var
    Flags: LongWord = 0;
    bRetry: Boolean = True;
  begin
    while bRetry do
    begin
      bRetry := False;
{$IF NOT DEFINED(LINUX)}
      if FVerify then Flags := fmOpenSync;
{$ENDIF}
      try
        TargetFileStream.Free; // In case stream was created but 'while' loop run again
        case Mode of
        fsohcmAppend:
          begin
            TargetFileStream := TFileStreamUAC.Create(TargetFileName, fmOpenReadWrite or Flags);
            TargetFileStream.Seek(0, soFromEnd); // seek to end
            TotalBytesToRead := SourceFileStream.Size;
          end;
        fsohcmResume:
          begin
            TargetFileStream := TFileStreamUAC.Create(TargetFileName, fmOpenReadWrite or Flags);
            NewPos := TargetFileStream.Seek(0, soFromEnd);
            SourceFileStream.Seek(NewPos, soFromBeginning);
            TotalBytesToRead := SourceFileStream.Size - NewPos;
          end
        else
          begin
            TargetFileStream := TFileStreamUAC.Create(TargetFileName, fmCreate or Flags);
            TotalBytesToRead := SourceFileStream.Size;
            if FReserveSpace then
            begin
              TargetFileStream.Capacity:= SourceFileStream.Size;
              TargetFileStream.Seek(0, fsFromBeginning);
            end;
          end;
        end;
      except
        on EFOpenError do
          bRetry := HandleError;
        on EFCreateError do
          bRetry := HandleError;
      end;
    end;
    if not Assigned(TargetFileStream) and (log_errors in gLogOptions) then
      logWrite(FOperationThread, rsMsgLogError + GetMsgByMode + ': ' + TargetFileName, lmtError, True);
  end;

  procedure doUpdate;
  begin
    with FStatistics do
    begin
      CurrentFileDoneBytes := CurrentFileDoneBytes + BytesRead;
      DoneBytes := DoneBytes + BytesRead;
      UpdateStatistics(FStatistics);
    end;
  end;

  {$IFDEF DARWIN}
  function tryCloneFirst: Boolean;
  begin
    Result:= False;
    if Mode = fsohcmDefault then begin
      Result:= TDarwinFileUtil.cloneFile( SourceFile.FullPath, TargetFileName, SourceFile.Size );
      if Result then begin
        BytesRead:= SourceFile.Size;
        doUpdate;
      end;
    end;
  end;
  {$ENDIF}

begin
  {$IFDEF DARWIN}
    Result:= tryCloneFirst;
    if Result then
      Exit;
  {$ENDIF}

  Result := False;

  { Check disk free space }
  if FCheckFreeSpace and GetDiskFreeSpace(ExtractFilePath(TargetFileName), iFreeDiskSize, iTotalDiskSize) then
  begin
    if SourceFile.Size > iFreeDiskSize then
    begin
      if FSkipAllBigFiles = True then
      begin
        Exit;
      end
      else
      begin
        case AskQuestion('', rsMsgNoFreeSpaceCont,
                         [fsourYes, fsourAll, fsourNo, fsourSkip, fsourSkipAll],
                         fsourYes, fsourNo) of
          fsourNo:
            AbortOperation;

          fsourSkip:
            Exit;

          fsourAll:
            FCheckFreeSpace := False;

          fsourSkipAll:
            begin
              FSkipAllBigFiles := True;
              Exit;
            end;
        end;
      end;
    end;
  end;

  if Assigned(FileCopyEx) and (Mode = fsohcmDefault) then
  begin
    if FVerify then
      Options:= FILE_COPY_NO_BUFFERING
    else begin
      Options:= 0;
    end;
    repeat
      bRetryWrite:= False;
      Result:= FileCopyUAC(SourceFile.FullPath, TargetFileName, Options, @FileCopyProgress, Self);
      if not Result then
      begin
        if FSkipCopyError then Exit;
        case AskQuestion('',
                         Format(rsMsgErrCannotCopyFile, [WrapTextSimple(SourceFile.FullPath, 64), WrapTextSimple(TargetFileName, 64)]) +
                         LineEnding + LineEnding + mbSysErrorMessage,
                         [fsourRetry, fsourSkip, fsourSkipAll, fsourAbort],
                         fsourRetry, fsourSkip) of
          fsourRetry:
            bRetryWrite := True;
          fsourAbort:
            AbortOperation;
          fsourSkip:
            Exit;
          fsourSkipAll:
            begin
              FSkipCopyError := True;
              Exit;
            end;
        end; // case
      end;
    until not bRetryWrite;
    if Result and FVerify then
    begin
      Result:= CompareFiles(SourceFile.FullPath, TargetFileName, SourceFile.Size);
    end;
    if Result then begin
      CopyProperties(SourceFile, TargetFileName);
    end;
    Exit;
  end;

  SourceFileStream := nil;
  TargetFileStream := nil; // for safety exception handling
  BytesToRead := FBufferSize;
  if FVerify then HashInit(Context, HASH_TYPE);
  try
    try
      OpenSourceFile;
      if not Assigned(SourceFileStream) then
        Exit;

{$IF DEFINED(LINUX)}
      if (Mode = fsohcmDefault) and ((FCopyOnWrite <> fsoogNo) or (FMode = fsohmMove)) then
      begin
        bRetryWrite:= FReserveSpace;
        FReserveSpace:= False;
        try
          OpenTargetFile;
        finally
          FReserveSpace:= bRetryWrite;
        end;
        if not Assigned(TargetFileStream) then
          Exit;

        Result:= fpCloneFile(SourceFileStream.Handle, TargetFileStream.Handle);

        if Result then
        begin
          FreeAndNil(TargetFileStream);
          CopyProperties(SourceFile, TargetFileName);
          Exit;
        end
        else if (FCopyOnWrite = fsoogYes) then
        begin
          bDeleteFile := True;
          if FSkipCopyError then Exit;
          case AskQuestion('',
                           Format(rsMsgErrCannotCopyFile, [WrapTextSimple(SourceFile.FullPath, 64), WrapTextSimple(TargetFileName, 64)]) +
                           LineEnding + LineEnding + mbSysErrorMessage,
                           [fsourSkip, fsourSkipAll, fsourAbort],
                           fsourSkip, fsourAbort) of
            fsourAbort:
              AbortOperation;
            fsourSkipAll:
              FSkipCopyError := True;
          end; // case
          Exit;
        end;

        if FReserveSpace then
        begin
          TargetFileStream.Capacity:= SourceFileStream.Size;
          TargetFileStream.Seek(0, fsFromBeginning);
        end;
      end else
{$ELSEIF DEFINED(DARWIN_COPY)}
      if (Mode = fsohcmDefault) then
      begin
        FReserveSpace:= False;

        OpenTargetFile;
        if not Assigned(TargetFileStream) then
          Exit;

        Result:= CopyFileF(SourceFileStream.Handle, TargetFileStream.Handle, Options, @FileCopyProgress, Self);

        if Result then
        begin
          FreeAndNil(SourceFileStream);
          FreeAndNil(TargetFileStream);

          if FVerify then
          begin
            Result:= CompareFiles(SourceFile.FullPath, TargetFileName, SourceFile.Size);
          end;
          if Result then begin
            CopyProperties(SourceFile, TargetFileName);
          end;
        end
        else begin
          bDeleteFile := True;
          if FSkipCopyError then Exit;
          case AskQuestion('',
                           Format(rsMsgErrCannotCopyFile, [WrapTextSimple(SourceFile.FullPath, 64), WrapTextSimple(TargetFileName, 64)]) +
                           LineEnding + LineEnding + mbSysErrorMessage,
                           [fsourSkip, fsourSkipAll, fsourAbort],
                           fsourSkip, fsourAbort) of
            fsourAbort:
              AbortOperation;
            fsourSkipAll:
              FSkipCopyError := True;
          end; // case
        end;
        Exit;
      end;
{$ENDIF}

      OpenTargetFile;
      if not Assigned(TargetFileStream) then
        Exit;

{$IF DEFINED(LINUX)}
      if FVerify then
        TargetFileStream.AutoSync:= True
      else if (fpFStatFS(TargetFileStream.Handle, @Sbfs) = 0) then
      begin
        case UInt32(Sbfs.fstype) of
          NFS_SUPER_MAGIC:
          begin
            TargetFileStream.AutoSync:= True;
          end;
        end;
      end;
      if TargetFileStream.AutoSync then
      begin
        if (fpFStat(TargetFileStream.Handle, Info) = 0) then
        begin
          if FCache.Device = QWord(Info.st_dev) then
            TargetFileStream.DirtyLimit:= FCache.DirtyLimit
          else
            FCache.Device:= QWord(Info.st_dev);
        end;
      end;
{$ENDIF}

      while TotalBytesToRead > 0 do
      begin
        // Without the following line the reading is very slow
        // if it tries to read past end of file.
        if TotalBytesToRead < BytesToRead then
          BytesToRead := TotalBytesToRead;

        repeat
          try
            bRetryRead := False;
            BytesRead := SourceFileStream.Read(FBuffer^, BytesToRead);

            if (BytesRead = 0) then
              Raise EReadError.Create(mbSysErrorMessage(GetLastOSError));

            if FVerify then HashUpdate(Context, FBuffer^, BytesRead);

            TotalBytesToRead := TotalBytesToRead - BytesRead;
            BytesToWrite := BytesRead;
            BytesWritten := 0;

            repeat
              try
                bRetryWrite := False;
                BytesWrittenTry := TargetFileStream.Write((FBuffer + BytesWritten)^, BytesToWrite);
                BytesWritten := BytesWritten + BytesWrittenTry;
                if BytesWrittenTry = 0 then
                begin
                  Raise EWriteError.Create(mbSysErrorMessage(GetLastOSError));
                end
                else if BytesWrittenTry < BytesToWrite then
                begin
                  bRetryWrite := True;
                  // Repeat and try to write the rest
                  Dec(BytesToWrite, BytesWrittenTry);
                end;
              except
                on E: EWriteError do
                  begin
                    { Check disk free space }
                    if GetDiskFreeSpace(ExtractFilePath(TargetFileName), iFreeDiskSize, iTotalDiskSize) and (BytesToWrite > iFreeDiskSize) then
                      begin
                        case AskQuestion(rsMsgNoFreeSpaceRetry, '',
                                         [fsourYes, fsourNo, fsourSkip],
                                         fsourYes, fsourNo) of
                          fsourYes:
                            bRetryWrite := True;
                          fsourNo:
                            AbortOperation;
                          fsourSkip:
                            Exit;
                        end; // case
                      end
                    else
                      begin
                        bDeleteFile := FSkipWriteError and not (Mode in [fsohcmAppend, fsohcmResume]);
                        if FSkipWriteError then Exit;
                        case AskQuestion(rsMsgErrEWrite + ' ' + TargetFileName + ':',
                                         E.Message,
                                         [fsourRetry, fsourSkip, fsourSkipAll, fsourAbort],
                                         fsourRetry, fsourSkip) of
                          fsourRetry:
                            bRetryWrite := True;
                          fsourAbort:
                            AbortOperation;
                          fsourSkip:
                            Exit;
                          fsourSkipAll:
                            begin
                              bDeleteFile := not (Mode in [fsohcmAppend, fsohcmResume]);
                              FSkipWriteError := True;
                              Exit;
                            end;
                        end; // case
                      end;

                  end; // on do
              end; // except
            until not bRetryWrite;
          except
            on E: EReadError do
              begin
                bDeleteFile := FSkipReadError and not (Mode in [fsohcmAppend, fsohcmResume]);
                if FSkipReadError then Exit;
                case AskQuestion(rsMsgErrERead + ' ' + SourceFile.FullPath + ':',
                                 E.Message,
                                 [fsourRetry, fsourSkip, fsourSkipAll, fsourAbort],
                                 fsourRetry, fsourSkip) of
                  fsourRetry:
                    bRetryRead := True;
                  fsourAbort:
                    AbortOperation;
                  fsourSkip:
                    Exit;
                  fsourSkipAll:
                    begin
                      bDeleteFile := not (Mode in [fsohcmAppend, fsohcmResume]);
                      FSkipReadError := True;
                      Exit;
                    end;
                end; // case
              end;
          end;
        until not bRetryRead;

        doUpdate;

        AppProcessMessages;
        CheckOperationState; // check pause and stop
      end;//while

      if FVerify then
      begin
        HashFinal(Context, Hash);
        TargetFileStream.Flush;
      end;

      Result:= True;

    except
      on EFileSourceOperationAborting do
      begin
        // Always delete file when user aborted operation.
        bDeleteFile := True;
        raise;
      end;
    end;

  finally
    FreeAndNil(SourceFileStream);
    if FVerify then Context.Free;
    if Assigned(TargetFileStream) then
    begin
{$IF DEFINED(LINUX)}
      if TargetFileStream.AutoSync then
        FCache.DirtyLimit:= TargetFileStream.DirtyLimit;
{$ENDIF}
      FreeAndNil(TargetFileStream);
      if TotalBytesToRead > 0 then
      begin
        // There was some error, because not all of the file has been copied.
        // Ask if delete the not completed target file.
        if bDeleteFile or
           (AskQuestion('', rsMsgDeletePartiallyCopied,
                        [fsourYes, fsourNo], fsourYes, fsourNo) = fsourYes) then
        begin
          DeleteFileUAC(TargetFileName);
        end;
      end;
      if Result and FVerify then begin
        Result:= CheckFileHash(TargetFileName, Hash, SourceFile.Size);
      end;
    end;
  end;

  if Result then CopyProperties(SourceFile, TargetFileName);
end;

procedure TFileSystemOperationHelper.CopyProperties(SourceFile: TFile;
  TargetFileName: String);
var
  Msg: String = '';
  ACopyTime: Boolean;
  CreationTime, LastAccessTime: TFileTimeEx;
  CopyAttrResult: TCopyAttributesOptions = [];
  ACopyAttributesOptions: TCopyAttributesOptions;
begin
  if FCopyAttributesOptions <> [] then
  begin
    ACopyAttributesOptions := FCopyAttributesOptions;
    if SourceFile.IsDirectory or SourceFile.IsLink then ACopyAttributesOptions += CopyAttributesOptionEx;
    ACopyTime := (FMode = fsohmMove) and ([caoCopyTime, caoCopyTimeEx] * ACopyAttributesOptions <> []);
    if ACopyTime then ACopyAttributesOptions -= [caoCopyTime, caoCopyTimeEx];
    if ACopyAttributesOptions <> [] then begin
      CopyAttrResult := FileCopyAttrUAC(SourceFile.FullPath, TargetFileName, ACopyAttributesOptions);
    end;
    if ACopyTime then
    try
      if fpCreationTime in SourceFile.AssignedProperties then
        CreationTime:= DateTimeToFileTimeEx(SourceFile.CreationTime)
      else begin
        CreationTime:= TFileTimeExNull;
      end;
      LastAccessTime:= DateTimeToFileTimeEx(SourceFile.LastAccessTime);
      // Copy time from properties because move operation change time of original folder
      if not FileSetTimeUAC(TargetFileName, DateTimeToFileTimeEx(SourceFile.ModificationTime),
                                            CreationTime, LastAccessTime) then
        CopyAttrResult += [caoCopyTime];
    except
      on E: EDateOutOfRange do CopyAttrResult += [caoCopyTime];
    end;
    if CopyAttrResult <> [] then
    begin
      case FSetPropertyError of
        fsoospeIgnoreErrors: ; // Do nothing
        fsoospeDontSet:
          FCopyAttributesOptions := FCopyAttributesOptions - CopyAttrResult;
        fsoospeNone:
          begin
            if caoCopyAttributes in CopyAttrResult then
              AddStrWithSep(Msg, Format(rsMsgErrSetAttribute, [TargetFileName]), LineEnding);
            if caoCopyTime in CopyAttrResult then
              AddStrWithSep(Msg, Format(rsMsgErrSetDateTime, [TargetFileName]), LineEnding);
            if caoCopyOwnership in CopyAttrResult then
              AddStrWithSep(Msg, Format(rsMsgErrSetOwnership, [TargetFileName]), LineEnding);
            if caoCopyPermissions in CopyAttrResult then
              AddStrWithSep(Msg, Format(rsMsgErrSetPermissions, [TargetFileName]), LineEnding);
            if caoCopyXattributes in CopyAttrResult then
              AddStrWithSep(Msg, Format(rsMsgErrSetXattribute, [TargetFileName]), LineEnding);

            case AskQuestion(Msg, '',
                             [fsourSkip, fsourSkipAll, fsourIgnoreAll, fsourAbort],
                             fsourSkip, fsourIgnoreAll) of
              //fsourSkip: do nothing
              fsourSkipAll:
                // Don't set properties that failed to be set anymore.
                FCopyAttributesOptions := FCopyAttributesOptions - CopyAttrResult;
              fsourIgnoreAll:
                FSetPropertyError := fsoospeIgnoreErrors;
              fsourAbort:
                AbortOperation;
            end;
          end
        else
          Assert(False, 'Invalid TFileSourceOperationOptionSetPropertyError value.');
      end;
    end;
  end;
end;

function TFileSystemOperationHelper.MoveFile(SourceFile: TFile; TargetFileName: String;
  Mode: TFileSystemOperationHelperCopyMode): Boolean;
var
  Message: String;
  RetryRename: Boolean;
begin
  if not (Mode in [fsohcmAppend, fsohcmResume]) then
  begin
    repeat
      RetryRename := True;
      if RenameFileUAC(SourceFile.FullPath, TargetFileName) then
        Exit(True);
      if (GetLastOSError <> ERROR_NOT_SAME_DEVICE) then
      begin
        if FSkipRenameError then Exit(False);
        Message := Format(rsMsgErrCannotMoveFile, [WrapTextSimple(SourceFile.FullPath, 100)]) +
                   LineEnding + LineEnding + mbSysErrorMessage;
        case AskQuestion('', Message, [fsourSkip, fsourRetry, fsourAbort, fsourSkipAll], fsourSkip, fsourAbort) of
          fsourSkip: Exit(False);
          fsourAbort: AbortOperation;
          fsourRetry: RetryRename := False;
          fsourSkipAll: FSkipRenameError := True;
        end;
      end;
    until RetryRename;
  end;

  if FVerify then FStatistics.TotalBytes += SourceFile.Size;
  if CopyFile(SourceFile, TargetFileName, Mode) then
  begin
    Result:= DeleteFile(SourceFile);
  end
  else
    Result := False;
end;

function TFileSystemOperationHelper.ProcessNode(aFileTreeNode: TFileTreeNode;
                                                CurrentTargetPath: String): Boolean;
var
  aFile: TFile;
  TargetName: String;
  ProcessedOk: Boolean;
  CurrentFileIndex: Integer;
  ADescription: TDescription;
  CurrentSubNode: TFileTreeNode;
  AskResult: TFileSourceOperationUIResponse;
begin
  Result := True;

  if FProcessComments then
  begin
    ADescription:= TDescription.Create(True);
  end;

  try

  for CurrentFileIndex := 0 to aFileTreeNode.SubNodesCount - 1 do
  begin
    CurrentSubNode := aFileTreeNode.SubNodes[CurrentFileIndex];
    aFile := CurrentSubNode.TheFile;

    if FRenamingRootDir and (aFile = FRootDir) then
      TargetName := CurrentTargetPath + FRenameMask
    else if FRenamingFiles then
      TargetName := CurrentTargetPath + ApplyRenameMask(FFileSource, aFile, FRenameNameMask, FRenameExtMask)
    else
      TargetName := CurrentTargetPath + FFileSource.GetFileName(aFile);

    with FStatistics do
    begin
      CurrentFileFrom := aFile.FullPath;
      CurrentFileTo := TargetName;
      CurrentFileTotalBytes := aFile.Size;
      CurrentFileDoneBytes := 0;
    end;

    UpdateStatistics(FStatistics);

    // Check if moving to the same file.
    if mbFileSame(TargetName, aFile.FullPath) then
    begin
      if (FMode = fsohmCopy) and FAutoRenameItSelf then
        TargetName := GetNextCopyName(TargetName, aFile.IsDirectory or aFile.IsLinkToDirectory)
      else begin
        if FSkipAllCopyItSelf then
          AskResult:= fsourSkip
        else begin
          AskResult:= AskQuestion(Format(rsMsgCanNotCopyMoveItSelf, [TargetName]), '',
                                  [fsourAbort, fsourSkip, fsourSkipAll], fsourAbort, fsourSkip);
          FSkipAllCopyItSelf:= (AskResult = fsourSkipAll);
        end;
        case AskResult of
          fsourAbort:
            AbortOperation();
        else
            begin
              Result := False;
              SkipStatistics(CurrentSubNode);
              AppProcessMessages;
              CheckOperationState;
              Continue;
            end;
        end;
      end;
    end;
{$IF DEFINED(MSWINDOWS)}
    // Check MAX_PATH
    if gLongNameAlert and (UTF8Length(TargetName) > MAX_PATH - 1) then
    begin
      if FMaxPathOption <> fsourInvalid then
        AskResult := FMaxPathOption
      else begin
        AskResult := AskQuestion(rsMtWarning + LineEnding + LineEnding + Format(rsMsgFilePathOverMaxPath,
                         [UTF8Length(TargetName), MAX_PATH - 1, LineEnding + WrapTextSimple(TargetName, 100) + LineEnding]), '',
                         [fsourIgnore, fsourSkip, fsourAbort, fsourIgnoreAll, fsourSkipAll], fsourIgnore, fsourSkip);
        if AskResult = fsourSkipAll then FMaxPathOption := fsourSkip;
      end;
      case AskResult of
        fsourAbort: AbortOperation();
        fsourSkip,
        fsourSkipAll:
          begin
            Result := False;
            SkipStatistics(CurrentSubNode);
            AppProcessMessages;
            CheckOperationState;
            Continue;
          end;
        fsourIgnore: ;
        fsourIgnoreAll: FMaxPathOption := fsourIgnore;
      end;
    end;
{$ENDIF}
    if aFile.IsLink then
      ProcessedOk := ProcessLink(CurrentSubNode, TargetName, ADescription)
    else if aFile.IsDirectory then
      ProcessedOk := ProcessDirectory(CurrentSubNode, TargetName, ADescription)
    else
      ProcessedOk := ProcessFile(CurrentSubNode, TargetName);

    if not ProcessedOk then
      Result := False
    // Process comments if need
    else if FProcessComments then
    begin
      case FMode of
        fsohmCopy:
          ADescription.CopyDescription(CurrentSubNode.TheFile.FullPath, TargetName);
        fsohmMove:
          ADescription.MoveDescription(CurrentSubNode.TheFile.FullPath, TargetName);
      end;
    end;

    AppProcessMessages;
    CheckOperationState;
  end;

  finally
    if FProcessComments then
    begin
      ADescription.SaveDescription;
      ADescription.Free;
    end;
  end;
end;

function TFileSystemOperationHelper.ProcessDirectory(aNode: TFileTreeNode;
  AbsoluteTargetFileName: String; ADescription: TDescription): Boolean;
var
  bRenameDirectory: Boolean;
  bRemoveDirectory: Boolean;
  NodeData: TFileTreeNodeData;
begin
  NodeData := aNode.Data as TFileTreeNodeData;

  // If some files will not be moved then source directory cannot be deleted.
  bRemoveDirectory := (FMode = fsohmMove) and (NodeData.SubnodesHaveExclusions = False);

  case TargetExists(aNode, AbsoluteTargetFileName) of
    fsoterSkip:
      begin
        Result := False;
        SkipStatistics(aNode);
      end;

    fsoterDeleted, fsoterNotExists:
      begin
        // Try moving whole directory tree. It can be done only if we don't have
        // to process each subnode: if there are no links, or they're not being
        // processed, if the files are not being renamed or excluded.
        bRenameDirectory:= (FMode = fsohmMove) and (not FRenamingFiles) and
                           ((FCorrectSymlinks = False) or (NodeData.SubnodesHaveLinks = False)) and
                           (NodeData.SubnodesHaveExclusions = False);

        if bRenameDirectory then
        begin
          bRenameDirectory:= RenameFileUAC(aNode.TheFile.FullPath, AbsoluteTargetFileName);

          if not bRenameDirectory and (GetLastOSError = ERROR_NOT_SAME_DEVICE) then
          begin
            if (not NodeData.Recursive) then
            begin
              with TFileSystemTreeBuilder.Create(AskQuestion, CheckOperationState) do
              try
                // In move operation don't follow symlinks.
                SymLinkOption := fsooslDontFollow;

                BuildFromNode(aNode);
                FStatistics.TotalFiles += FilesCount;
                FStatistics.TotalBytes += FilesSize;
              finally
                Free;
              end;
              NodeData.Recursive:= True;
            end;
          end;
        end;

        if bRenameDirectory then
        begin
          // Success.
          CountStatistics(aNode);
          Result := True;
          bRemoveDirectory := False;
        end
        else if NodeData.Recursive then
        begin
          // Create target directory.
          if CreateDirectoryUAC(AbsoluteTargetFileName) then
          begin
            // Copy/Move all files inside.
            Result := ProcessNode(aNode, IncludeTrailingPathDelimiter(AbsoluteTargetFileName));
            // Copy attributes after copy/move directory contents, because this operation can change date/time
            CopyProperties(aNode.TheFile, AbsoluteTargetFileName);
          end
          else
          begin
            // Error - all files inside not copied/moved.
            ShowError(rsMsgLogError + Format(rsMsgErrForceDir, [AbsoluteTargetFileName]) + LineEnding + LineEnding + mbSysErrorMessage);
            Result := False;
            CountStatistics(aNode);
          end;
        end
        else begin
          ShowError(rsMsgLogError + Format(rsMsgErrCannotMoveDirectory, [aNode.TheFile.FullPath]) + LineEnding + LineEnding + mbSysErrorMessage);
          Result := False;
          CountStatistics(aNode);
        end;
      end;

    fsoterAddToTarget:
      begin
        if (FMode = fsohmMove) and (not NodeData.Recursive) then
        begin
          with TFileSystemTreeBuilder.Create(AskQuestion, CheckOperationState) do
          try
            // In move operation don't follow symlinks.
            SymLinkOption := fsooslDontFollow;

            BuildFromNode(aNode);
            FStatistics.TotalFiles += FilesCount;
            FStatistics.TotalBytes += FilesSize;
          finally
            Free;
          end;
        end;
        // Don't create existing directory, but copy files into it.
        Result := ProcessNode(aNode, IncludeTrailingPathDelimiter(AbsoluteTargetFileName));
      end;

    else
      raise Exception.Create('Invalid TargetExists result');
  end;

  if bRemoveDirectory and Result then
  begin
    if FProcessComments then
    begin
      ADescription.RemoveDescription;
    end;
    if FileIsReadOnly(aNode.TheFile.Attributes) then
      FileSetReadOnlyUAC(aNode.TheFile.FullPath, False);
    RemoveDirectoryUAC(aNode.TheFile.FullPath);
  end;
end;

function TFileSystemOperationHelper.ProcessLink(aNode: TFileTreeNode;
  AbsoluteTargetFileName: String; ADescription: TDescription): Boolean;
var
  LinkTarget, CorrectedLink: String;
  aFile: TFile;
  aSubNode: TFileTreeNode;
begin
  Result := True;

  // If link was followed then it's target is stored in a subnode.
  if aNode.SubNodesCount > 0 then
  begin
    aSubNode := aNode.SubNodes[0];
    //DCDebug('Link ' + aFile.FullPath + ' followed to '
    //        + (aSubNode.TheFile as TFileSystemFile).FullPath
    //        + ' will be copied as: ' + AbsoluteTargetFileName);
    if aSubNode.TheFile.AttributesProperty.IsDirectory then
      Result := ProcessDirectory(aSubNode, AbsoluteTargetFileName, ADescription)
    else
      Result := ProcessFile(aSubNode, AbsoluteTargetFileName);

    Exit; // exit without counting statistics, because they are not counted for followed links
  end;

  aFile := aNode.TheFile;

  case TargetExists(aNode, AbsoluteTargetFileName) of
    fsoterSkip:
      Result := False;

    fsoterDeleted, fsoterNotExists:
      begin
        if (FMode <> fsohmMove) or
           (not RenameFileUAC(aFile.FullPath, AbsoluteTargetFileName)) then
        begin
          LinkTarget := ReadSymLink(aFile.FullPath);     // use sLinkTo ?
          if LinkTarget <> '' then
          begin
            if FCorrectSymlinks then
            begin
              CorrectedLink := GetAbsoluteFileName(aFile.Path, LinkTarget);

              // If the link was relative - make also the corrected link relative.
              if GetPathType(LinkTarget) = ptRelative then
                LinkTarget := ExtractRelativepath(AbsoluteTargetFileName, CorrectedLink)
              else
                LinkTarget := CorrectedLink;
            end;

            if CreateSymbolicLinkUAC(LinkTarget, AbsoluteTargetFileName, aFile.Attributes) then
            begin
              CopyProperties(aFile, AbsoluteTargetFileName);
              if (FMode = fsohmMove) then Result:= DeleteFile(aFile);
            end
            else
            begin
              if not FSkipCreateSymLinkError then
              begin
                case AskQuestion(rsSymErrCreate.TrimRight(['.']) + ' ' +
                                 WrapTextSimple(AbsoluteTargetFileName, 64) +
                                 LineEnding + LineEnding + mbSysErrorMessage, '',
                                 [fsourSkip, fsourSkipAll, fsourAbort],
                                 fsourSkip, fsourAbort) of
                  fsourAbort:
                    AbortOperation;
                  fsourSkip: ; // Do nothing
                  fsourSkipAll:
                    FSkipCreateSymLinkError := True;
                end;
              end;
              Result := False;
            end;
          end
          else
          begin
            DCDebug('Error reading link');
            Result := False;
          end;
        end;
      end;

    fsoterAddToTarget:
      raise Exception.Create('Cannot add to link');

    else
      raise Exception.Create('Invalid TargetExists result');
  end;

  if Result = True then
  begin
    LogMessage(Format(rsMsgLogSuccess + rsMsgLogSymLink, [aNode.TheFile.FullPath + ' -> ' + AbsoluteTargetFileName]),
               [log_cp_mv_ln], lmtSuccess);
  end
  else begin
    LogMessage(Format(rsMsgLogError + rsMsgLogSymLink, [aNode.TheFile.FullPath + ' -> ' + AbsoluteTargetFileName]),
               [log_cp_mv_ln], lmtError);
  end;

  Inc(FStatistics.DoneFiles);
  UpdateStatistics(FStatistics);
end;

function TFileSystemOperationHelper.PrepareSourceFile(SourceFile: TFile): Boolean;
{$IFNDEF DARWIN}
begin
  Result := True;
end;
{$ELSE}
const
  PollInterval = 100;   // ms between progress/cancel checks
  NoChangeRetries = 8;  // grace period when no presenter picks the file up (~2 s)
var
  Materializer: TDarwinFileMaterializer;
  DeliveredBytes, SavedDoneBytes: Int64;
  SavedBytesPerSecond: Int64;
  SavedRemainingTime: TDateTime;
  State: TFileMaterializeState;
  AskResult: TFileSourceOperationUIAnswer;
  RetryCount: Integer;
  ErrMsg: String;
  WaitStartTick, ElapsedMs: QWord;
  Speed: Double;
begin
  Result := True;
  // Only files whose content is provided lazily by another application
  // (for example Windows App placeholders) need to be materialized first.
  if not TDarwinFileMaterializer.IsPlaceholder(SourceFile.FullPath, DeliveredBytes) then
    Exit;

  SavedDoneBytes := FStatistics.CurrentFileDoneBytes;
  SavedBytesPerSecond := FStatistics.BytesPerSecond;
  SavedRemainingTime := FStatistics.RemainingTime;
  RetryCount := 0;
  try
    repeat
      ErrMsg := '';
      Materializer := TDarwinFileMaterializer.Create(SourceFile.FullPath);
      try
        if not Materializer.Start then
          Exit(True); // file is not a placeholder anymore

        // Indeterminate progress while waiting for the source application.
        FStatistics.CurrentFileDoneBytes := -1;
        UpdateStatistics(FStatistics);

        WaitStartTick := GetTickCount64;
        State := fmsRunning;
        while State = fmsRunning do
        begin
          CheckOperationState;
          State := Materializer.Poll(DeliveredBytes);
          if State = fmsRunning then
          begin
            if DeliveredBytes > 0 then
            begin
              FStatistics.CurrentFileDoneBytes := DeliveredBytes;
              // Report delivery speed/ETA of the source application, because
              // the regular statistics only do it when DoneBytes changes.
              ElapsedMs := GetTickCount64 - WaitStartTick;
              if ElapsedMs > 0 then
              begin
                Speed := (Double(DeliveredBytes) * 1000) / ElapsedMs;
                FStatistics.BytesPerSecond := Trunc(Speed);
                if (Speed > 0) and (DeliveredBytes < SourceFile.Size) then
                  FStatistics.RemainingTime := (SourceFile.Size - DeliveredBytes) / Speed / SecsPerDay
                else
                  FStatistics.RemainingTime := 0;
              end;
            end
            else
            begin
              FStatistics.CurrentFileDoneBytes := -1;
              FStatistics.BytesPerSecond := 0;
              FStatistics.RemainingTime := -1;
            end;
            UpdateStatistics(FStatistics);
            Sleep(PollInterval);
          end;
        end;
        ErrMsg := Materializer.ErrorMessage;
      finally
        Materializer.Free; // cancels and joins the coordinator thread if still running
      end;

      case State of
        fmsDone:
          Exit(True);

        fmsNoChange:
          begin
            // Coordination finished but the file is still a placeholder:
            // either no presenter (yet) or a legitimate sparse file.
            Inc(RetryCount);
            if RetryCount <= NoChangeRetries then
              Sleep(250)
            else
            begin
              AskResult := AskQuestion(
                Format(rsMsgSourceFileNotDelivered, [WrapTextSimple(SourceFile.FullPath, 64)]),
                rsMsgSourceFileNotDeliveredQuestion,
                [fsourRetry, fsourSkip, fsourIgnore, fsourAbort], fsourRetry, fsourSkip);
              case AskResult of
                fsourRetry: RetryCount := 0;
                fsourSkip: Exit(False);
                fsourIgnore: Exit(True); // copy as is
              else
                AbortOperation;
              end;
            end;
          end;

        fmsFailed:
          begin
            if FSkipAllSourceFileError then
              Exit(False);
            AskResult := AskQuestion(
              Format(rsMsgSourceFileDeliveryFailed, [WrapTextSimple(SourceFile.FullPath, 64), ErrMsg]),
              '', [fsourRetry, fsourSkip, fsourSkipAll, fsourAbort], fsourRetry, fsourSkip);
            case AskResult of
              fsourRetry: ;
              fsourSkip: Exit(False);
              fsourSkipAll:
                begin
                  FSkipAllSourceFileError := True;
                  Exit(False);
                end;
            else
              AbortOperation;
            end;
          end;
      end;
    until False;
  finally
    FStatistics.CurrentFileDoneBytes := SavedDoneBytes;
    FStatistics.BytesPerSecond := SavedBytesPerSecond;
    FStatistics.RemainingTime := SavedRemainingTime;
    UpdateStatistics(FStatistics);
  end;
end;
{$ENDIF}

function TFileSystemOperationHelper.ProcessFile(aNode: TFileTreeNode; AbsoluteTargetFileName: String): Boolean;
var
  OldDoneBytes, OldTotalBytes: Int64; // for if there was an error
begin
  // If there will be an error the DoneBytes value
  // will be inconsistent, so remember it here.
  OldDoneBytes := FStatistics.DoneBytes;
  OldTotalBytes := FStatistics.TotalBytes;

  // Skip descript.ion, it will be processed below
  if FProcessComments and (FStatistics.TotalFiles > 1) and mbCompareFileNames(aNode.TheFile.Name, DESCRIPT_ION) then
    Result:= True
  else begin
    Result:= False;

{$IF DEFINED(UNIX)}
    if not fpS_ISREG(aNode.TheFile.Attributes) then
    begin
      if FSkipAllSpecialFiles then Exit(False);

      case AskQuestion('', Format(rsMsgCannotCopySpecialFile, [LineEnding + aNode.TheFile.FullPath]),
                       [fsourSkip, fsourSkipAll, fsourAbort],
                       fsourSkip, fsourAbort) of
        fsourSkip:
          Exit(False);
        fsourSkipAll:
          begin
            FSkipAllSpecialFiles:= True;
            Exit(False);
          end
        else
          AbortOperation;
        end;
    end;
{$ENDIF}

    if (aNode.TheFile.Size > GetDiskMaxFileSize(ExtractFileDir(AbsoluteTargetFileName))) then
      case AskQuestion('', Format(rsMsgFileSizeTooBig, [FFileSource.GetFileName(aNode.TheFile)]),
                       [fsourSkip, fsourAbort],
                       fsourSkip, fsourAbort) of
        fsourSkip:
          Result := False;
        else
          AbortOperation;
      end
    else
      case TargetExists(aNode, AbsoluteTargetFileName) of

        fsoterSkip:
        begin
          with FStatistics do
          begin
            Inc(DoneFiles);
            Dec(TotalBytes, aNode.TheFile.Size);
            if FVerify and (FMode = fsohmCopy) then
              Dec(TotalBytes, aNode.TheFile.Size);
            UpdateStatistics(FStatistics);
          end;
          Exit(False);
        end;

        fsoterDeleted, fsoterNotExists:
          if PrepareSourceFile(aNode.TheFile) then
            Result := MoveOrCopy(aNode.TheFile, AbsoluteTargetFileName, fsohcmDefault);

        fsoterAddToTarget:
          if PrepareSourceFile(aNode.TheFile) then
            Result := MoveOrCopy(aNode.TheFile, AbsoluteTargetFileName, fsohcmAppend);

        fsoterResume:
          if PrepareSourceFile(aNode.TheFile) then
            Result := MoveOrCopy(aNode.TheFile, AbsoluteTargetFileName, fsohcmResume);

        else
          raise Exception.Create('Invalid TargetExists result');
      end;
  end;

  if Result = True then
    begin
      LogMessage(Format(rsMsgLogSuccess+FLogCaption, [aNode.TheFile.FullPath + ' -> ' + AbsoluteTargetFileName]),
                 [log_cp_mv_ln], lmtSuccess);
    end
  else
    begin
      LogMessage(Format(rsMsgLogError+FLogCaption, [aNode.TheFile.FullPath + ' -> ' + AbsoluteTargetFileName]),
                 [log_cp_mv_ln], lmtError);
    end;

  with FStatistics do
  begin
    DoneFiles := DoneFiles + 1;
    if not Result then
    begin
      DoneBytes := OldDoneBytes + aNode.TheFile.Size;
      // Increase DoneBytes twice when copy file or move file between different partitions
      if FVerify and ((FMode = fsohmCopy) or (OldTotalBytes <> TotalBytes)) then
        DoneBytes += aNode.TheFile.Size;
    end;
    UpdateStatistics(FStatistics);
  end;
end;

// ----------------------------------------------------------------------------

function TFileSystemOperationHelper.TargetExists(aNode: TFileTreeNode;
  var AbsoluteTargetFileName: String): TFileSystemOperationTargetExistsResult;
var
  Attrs, LinkTargetAttrs: TFileAttrs;
  SourceFile: TFile;

  function DoDirectoryExists(AllowCopyInto: Boolean; AllowDeleteDirectory: Boolean): TFileSystemOperationTargetExistsResult;
  begin
    case DirExists(SourceFile, AbsoluteTargetFileName, AllowCopyInto, AllowDeleteDirectory) of
      fsoodeSkip:
        Exit(fsoterSkip);
      fsoodeDelete:
        begin
          DeleteFileUAC(AbsoluteTargetFileName);
          Exit(fsoterDeleted);
        end;
      fsoodeCopyInto:
        begin
          Exit(fsoterAddToTarget);
        end;
      else
        raise Exception.Create('Invalid dir exists option');
    end;
  end;

  function DoFileExists(AllowAppend: Boolean): TFileSystemOperationTargetExistsResult;
  begin
    case FileExists(SourceFile, AbsoluteTargetFileName, AllowAppend) of
      fsoofeSkip:
        Exit(fsoterSkip);
      fsoofeOverwrite:
        begin
          if FileIsReadOnly(Attrs) then
            FileSetReadOnlyUAC(AbsoluteTargetFileName, False);
          if FPS_ISLNK(Attrs) or (FMode = fsohmMove) then
          begin
            DeleteFileUAC(AbsoluteTargetFileName);
            Exit(fsoterDeleted);
          end;
          Exit(fsoterNotExists);
        end;
      fsoofeAppend:
        begin
          Exit(fsoterAddToTarget);
        end;
      fsoofeResume:
        begin
          Exit(fsoterResume);
        end;
      fsoofeAutoRenameTarget,
      fsoofeAutoRenameSource:
        begin
          Exit(fsoterRenamed);
        end
      else
        raise Exception.Create('Invalid file exists option');
    end;
  end;

  function DoLinkExists(): TFileSystemOperationTargetExistsResult;
  begin
    case FileExists(SourceFile, AbsoluteTargetFileName, False) of
      fsoofeSkip:
        Exit(fsoterSkip);
      fsoofeOverwrite:
        begin
          if FileIsReadOnly(Attrs) then
          begin
            FileSetReadOnlyUAC(AbsoluteTargetFileName, False);
          end;
          if FPS_ISDIR(Attrs) then
            RemoveDirectoryUAC(AbsoluteTargetFileName)
          else begin
            DeleteFileUAC(AbsoluteTargetFileName);
          end;
          Exit(fsoterDeleted);
        end;
      fsoofeAutoRenameTarget,
      fsoofeAutoRenameSource:
        begin
          Exit(fsoterRenamed);
        end
      else
        raise Exception.Create('Invalid link exists option');
    end;
  end;

  function IsLinkFollowed: Boolean;
  begin
    // If link was followed then it's target is stored in a subnode.
    Result := SourceFile.AttributesProperty.IsLink and (aNode.SubNodesCount > 0);
  end;

  function AllowAppendFile: Boolean;
  begin
    Result := (not SourceFile.AttributesProperty.IsDirectory) and (not FReserveSpace) and
              ((not SourceFile.AttributesProperty.IsLink) or
               (IsLinkFollowed and (not aNode.SubNodes[0].TheFile.AttributesProperty.IsDirectory)));
  end;

  function AllowCopyInto: Boolean;
  begin
    Result := (SourceFile.IsDirectory and not SourceFile.IsLinkToDirectory) or
              (IsLinkFollowed and aNode.SubNodes[0].TheFile.IsDirectory);
  end;

begin
  repeat
    Attrs := FileGetAttrUAC(AbsoluteTargetFileName);
    if Attrs <> faInvalidAttributes then
    begin
      SourceFile := aNode.TheFile;

      // Target exists - ask user what to do.
      if FPS_ISLNK(Attrs) then
      begin
        // Check if target of the link exists.
        LinkTargetAttrs := FileGetAttrUAC(AbsoluteTargetFileName, True);
        if (LinkTargetAttrs <> faInvalidAttributes) then
        begin
          if FPS_ISDIR(LinkTargetAttrs) then
          begin
            if (SourceFile.IsLinkToDirectory and not IsLinkFollowed) then
              Result := DoLinkExists()
            else
              Result := DoDirectoryExists(AllowCopyInto, False);
          end
          else
            Result := DoLinkExists();
        end
        else
          // Target of link doesn't exist. Treat link as file and don't allow append.
          Result := DoLinkExists();
      end
      else if FPS_ISDIR(Attrs) then
      begin
        Result := DoDirectoryExists(AllowCopyInto, False)
      end
      else
        // Existing target is a file.
        Result := DoFileExists(AllowAppendFile);
    end
    else
      Result := fsoterNotExists;
  until Result <> fsoterRenamed;
end;

function TFileSystemOperationHelper.DirExists(
             aFile: TFile;
             AbsoluteTargetFileName: String;
             AllowCopyInto: Boolean;
             AllowDelete: Boolean): TFileSourceOperationOptionDirectoryExists;
var
  Message: String;
  PossibleResponses: array of TFileSourceOperationUIResponse = nil;
  DefaultOkResponse: TFileSourceOperationUIResponse;

  procedure AddResponse(Response: TFileSourceOperationUIResponse);
  begin
    SetLength(PossibleResponses, Length(PossibleResponses) + 1);
    PossibleResponses[Length(PossibleResponses) - 1] := Response;
  end;

begin
  if (FDirExistsOption = fsoodeNone) or
     ((FDirExistsOption = fsoodeDelete) and (AllowDelete = False)) or
     ((FDirExistsOption = fsoodeCopyInto) and (AllowCopyInto = False)) then
    begin
      if AllowDelete then
        AddResponse(fsourOverwrite);
      if AllowCopyInto then
      begin
        AddResponse(fsourCopyInto);
        AddResponse(fsourCopyIntoAll);
      end;
      AddResponse(fsourSkip);
      if AllowDelete then
        AddResponse(fsourOverwriteAll);
      if AllowCopyInto or AllowDelete then
        AddResponse(fsourSkipAll);
      AddResponse(fsourCancel);

      if AllowCopyInto then
        DefaultOkResponse := fsourCopyInto
      else if AllowDelete then
        DefaultOkResponse := fsourOverwrite
      else
        DefaultOkResponse := fsourSkip;

      if AllowCopyInto or AllowDelete then
        Message:= Format(rsMsgFolderExistsRwrt, [AbsoluteTargetFileName])
      else begin
        Message:= Format(rsMsgCannotOverwriteDirectory, [AbsoluteTargetFileName, aFile.FullPath]);
      end;

      case AskQuestion(Message, '',
                       PossibleResponses, DefaultOkResponse, fsourSkip) of
        fsourOverwrite:
          Result := fsoodeDelete;
        fsourCopyInto:
          Result := fsoodeCopyInto;
        fsourCopyIntoAll:
          begin
            FDirExistsOption := fsoodeCopyInto;
            Result := fsoodeCopyInto;
          end;
        fsourSkip:
          Result := fsoodeSkip;
        fsourOverwriteAll:
          begin
            FDirExistsOption := fsoodeDelete;
            Result := fsoodeDelete;
          end;
        fsourSkipAll:
          begin
            FDirExistsOption := fsoodeSkip;
            Result := fsoodeSkip;
          end;
        fsourNone,
        fsourCancel:
          AbortOperation;
      end;
    end

    else
      Result := FDirExistsOption;
end;

procedure TFileSystemOperationHelper.QuestionActionHandler(
  Action: TFileSourceOperationUIAction);
begin
  if Action = fsouaCompare then
    ShowCompareFilesUI(FCurrentFile, FCurrentTargetFilePath);
end;

function TFileSystemOperationHelper.FileExists(aFile: TFile;
  var AbsoluteTargetFileName: String; AllowAppend: Boolean
  ): TFileSourceOperationOptionFileExists;
const
  Responses: array[0..13] of TFileSourceOperationUIResponse
    = (fsourOverwrite, fsourSkip, fsourRenameSource,
       fsourOverwriteAll, fsourSkipAll, fsourResume,
       fsourOverwriteOlder, fsourCancel, fsouaCompare,
       fsourAppend, fsourOverwriteSmaller, fsourOverwriteLarger,
       fsourAutoRenameSource, fsourAutoRenameTarget);
  ResponsesNoAppend: array[0..11] of TFileSourceOperationUIResponse
    = (fsourOverwrite, fsourSkip, fsourRenameSource,
       fsourOverwriteAll, fsourSkipAll, fsouaCompare,
       fsourOverwriteOlder, fsourCancel, fsourOverwriteSmaller,
       fsourOverwriteLarger, fsourAutoRenameSource, fsourAutoRenameTarget);
var
  Answer: Boolean;
  Message: String;
  PossibleResponses: TFileSourceOperationUIResponses;

  function RenameTarget: TFileSourceOperationOptionFileExists;
  var
    bRetry: Boolean;
  begin
    repeat
      Message:= GetNextCopyName(AbsoluteTargetFileName, aFile.IsDirectory or aFile.IsLinkToDirectory);

      if RenameFileUAC(AbsoluteTargetFileName, Message) then
        Exit(fsoofeAutoRenameTarget);

      bRetry:= False;
      Message:= Format(rsMsgErrRename, [AbsoluteTargetFileName, Message]);
      case AskQuestion(Message, '',
                       [fsourRetry, fsourSkip, fsourSkipAll, fsourAbort], fsourRetry, fsourSkip) of
        fsourRetry:
          bRetry:= True;
        fsourSkip:
          Result := fsoofeSkip;
        fsourSkipAll:
          begin
            FFileExistsOption := fsoofeSkip;
            Result := fsoofeSkip;
          end;
        fsourNone,
        fsourAbort:
          AbortOperation;
      end;
    until not bRetry;
  end;

  function OverwriteOlder: TFileSourceOperationOptionFileExists;
  begin
    if CompareDateTime(aFile.ModificationTime, FileTimeToDateTimeEx(mbFileGetTime(AbsoluteTargetFileName))) = GreaterThanValue then
      Result := fsoofeOverwrite
    else
      Result := fsoofeSkip;
  end;

  function OverwriteSmaller: TFileSourceOperationOptionFileExists;
  begin
    if aFile.Size > mbFileSize(AbsoluteTargetFileName) then
      Result := fsoofeOverwrite
    else
      Result := fsoofeSkip;
  end;

  function OverwriteLarger: TFileSourceOperationOptionFileExists;
  begin
    if aFile.Size < mbFileSize(AbsoluteTargetFileName) then
      Result := fsoofeOverwrite
    else
      Result := fsoofeSkip;
  end;

begin
  case FFileExistsOption of
    fsoofeNone:
      repeat
        Answer := True;
        case AllowAppend of
          True :  PossibleResponses := Responses;
          False:  PossibleResponses := ResponsesNoAppend;
        end;
        Message:= FileExistsMessage(AbsoluteTargetFileName, aFile.FullPath,
                                    aFile.Size, aFile.ModificationTime);
        FCurrentFile := aFile;
        FCurrentTargetFilePath := AbsoluteTargetFileName;
        case AskQuestion(Message, '',
                         PossibleResponses, fsourOverwrite, fsourSkip,
                         @QuestionActionHandler) of
          fsourOverwrite:
            Result := fsoofeOverwrite;
          fsourSkip:
            Result := fsoofeSkip;
          fsourAppend:
            begin
              //FFileExistsOption := fsoofeAppend; - for AppendAll
              Result := fsoofeAppend;
            end;
          fsourResume:
            begin
              Result := fsoofeResume;
            end;
          fsourOverwriteAll:
            begin
              FFileExistsOption := fsoofeOverwrite;
              Result := fsoofeOverwrite;
            end;
          fsourSkipAll:
            begin
              FFileExistsOption := fsoofeSkip;
              Result := fsoofeSkip;
            end;
          fsourOverwriteOlder:
            begin
              FFileExistsOption := fsoofeOverwriteOlder;
              Result:= OverwriteOlder;
            end;
          fsourOverwriteSmaller:
            begin
              FFileExistsOption := fsoofeOverwriteSmaller;
              Result:= OverwriteSmaller;
            end;
          fsourOverwriteLarger:
            begin
              FFileExistsOption := fsoofeOverwriteLarger;
              Result:= OverwriteLarger;
            end;
          fsourAutoRenameSource:
            begin
              Result:= fsoofeAutoRenameSource;
              FFileExistsOption:= fsoofeAutoRenameSource;
              AbsoluteTargetFileName:= GetNextCopyName(AbsoluteTargetFileName, aFile.IsDirectory or aFile.IsLinkToDirectory);
            end;
          fsourAutoRenameTarget:
            begin
              FFileExistsOption := fsoofeAutoRenameTarget;
              Result:= RenameTarget;
            end;
          fsourRenameSource:
            begin
              Message:= ExtractFileName(AbsoluteTargetFileName);
              Answer:= ShowInputQuery(FOperationThread, Application.Title, rsEditNewFileName, Message);
              if Answer then
              begin
                Result:= fsoofeAutoRenameSource;
                AbsoluteTargetFileName:= ExtractFilePath(AbsoluteTargetFileName) + Message;
              end;
            end;
          fsourNone,
          fsourCancel:
            AbortOperation;
        end;
        until Answer;
    fsoofeOverwriteOlder:
      begin
        Result:= OverwriteOlder;
      end;
    fsoofeOverwriteSmaller:
      begin
        Result:= OverwriteSmaller;
      end;
    fsoofeOverwriteLarger:
      begin
        Result:= OverwriteLarger;
      end;
    fsoofeAutoRenameTarget:
      begin
        Result:= RenameTarget;
      end;
    fsoofeAutoRenameSource:
      begin
        Result:= fsoofeAutoRenameSource;
        AbsoluteTargetFileName:= GetNextCopyName(AbsoluteTargetFileName, aFile.IsDirectory or aFile.IsLinkToDirectory);
      end;

    else
      Result := FFileExistsOption;
  end;
end;

procedure TFileSystemOperationHelper.SkipStatistics(aNode: TFileTreeNode);

  procedure SkipNodeStatistics(aNode: TFileTreeNode);
  var
    aFileAttrs: TFileAttributesProperty;
    i: Integer;
  begin
    aFileAttrs := aNode.TheFile.AttributesProperty;

    with FStatistics do
    begin
      if aFileAttrs.IsDirectory then
      begin
        // No statistics for directory.
        // Go through subdirectories.
        for i := 0 to aNode.SubNodesCount - 1 do
          SkipNodeStatistics(aNode.SubNodes[i]);
      end
      else if aFileAttrs.IsLink then
      begin
        // Count only not-followed links.
        if aNode.SubNodesCount = 0 then
          TotalFiles := TotalFiles - 1
        else
          // Count target of link.
          SkipNodeStatistics(aNode.SubNodes[0]);
      end
      else
      begin
        // Count files.
        TotalFiles := TotalFiles - 1;
        TotalBytes := TotalBytes - aNode.TheFile.Size;
      end;
    end;
  end;

begin
  SkipNodeStatistics(aNode);
  UpdateStatistics(FStatistics);
end;

procedure TFileSystemOperationHelper.ShowError(sMessage: String);
begin
  if gSkipFileOpError then
  begin
    if log_errors in gLogOptions then
      logWrite(FOperationThread, sMessage, lmtError, True);
  end
  else
  begin
    if AskQuestion(sMessage, '', [fsourSkip, fsourAbort],
                   fsourSkip, fsourAbort) <> fsourSkip then
    begin
      AbortOperation;
    end;
  end;
end;

procedure TFileSystemOperationHelper.LogMessage(sMessage: String; logOptions: TLogOptions; logMsgType: TLogMsgType);
begin
  case logMsgType of
    lmtError:
      if not (log_errors in gLogOptions) then Exit;
    lmtInfo:
      if not (log_info in gLogOptions) then Exit;
    lmtSuccess:
      if not (log_success in gLogOptions) then Exit;
  end;

  if logOptions <= gLogOptions then
  begin
    logWrite(FOperationThread, sMessage, logMsgType);
  end;
end;

function TFileSystemOperationHelper.DeleteFile(SourceFile: TFile): Boolean;
var
  Message: String;
  RetryDelete: Boolean;
begin
  repeat
    RetryDelete := True;
    if FileIsReadOnly(SourceFile.Attributes) then
      FileSetReadOnlyUAC(SourceFile.FullPath, False);
    Result := DeleteFileUAC(SourceFile.FullPath);
    if (not Result) and (FDeleteFileOption = fsourInvalid) then
    begin
      Message := Format(rsMsgNotDelete, [WrapTextSimple(SourceFile.FullPath, 100)]) + LineEnding + LineEnding + mbSysErrorMessage;
      case AskQuestion('', Message, [fsourSkip, fsourRetry, fsourAbort, fsourSkipAll], fsourSkip, fsourAbort) of
        fsourAbort: AbortOperation;
        fsourRetry: RetryDelete := False;
        fsourSkipAll: FDeleteFileOption := fsourSkipAll;
      end;
    end;
  until RetryDelete;
end;

function TFileSystemOperationHelper.CheckFileHash(const FileName, Hash: String;
  Size: Int64): Boolean;
const
  BLOCK_SIZE = $20000;
var
  Handle: THandle;
  FileHash: String;
  bRetryRead: Boolean;
  Context: THashContext;
  Buffer, Aligned: Pointer;
  TotalBytesToRead: Int64 = 0;
  BytesRead, BytesToRead: Int64;
begin
  Result := False;
  FStatistics.CurrentFileDoneBytes:= 0;
  // Flag fmOpenDirect requires: file access sizes must be for a number of bytes
  // that is an integer multiple of the volume block size, file access buffer
  // addresses for read and write operations should be physical block size aligned
  BytesToRead:= BLOCK_SIZE;
  Buffer:= GetMem(BytesToRead * 2 - 1);
  {$PUSH}{$HINTS OFF}{$WARNINGS OFF}
  Aligned:= Pointer(PtrUInt(Buffer + BytesToRead - 1) and not (BytesToRead - 1));
  {$POP}
  HashInit(Context, HASH_TYPE);
  try
    Handle:= FileOpenUAC(FileName, fmOpenRead or fmShareDenyWrite or fmOpenSync or fmOpenDirect);

    if Handle = feInvalidHandle then
    begin
      case AskQuestion(rsMsgVerify, rsMsgErrEOpen + ' ' + FileName,
                       [fsourSkip, fsourAbort],
                       fsourAbort, fsourSkip) of
        fsourAbort:
          AbortOperation();
        fsourSkip:
          Exit(False);
      end; // case
    end
    else begin
      TotalBytesToRead := Size;

      while TotalBytesToRead > 0 do
      begin
        repeat
          try
            bRetryRead := False;
            BytesRead := FileRead(Handle, Aligned^, BytesToRead);

            if (BytesRead <= 0) then
              Raise EReadError.Create(mbSysErrorMessage(GetLastOSError));

            TotalBytesToRead := TotalBytesToRead - BytesRead;

            HashUpdate(Context, Aligned^, BytesRead);

          except
            on E: EReadError do
              begin
                case AskQuestion(rsMsgVerify + ' ' + rsMsgErrERead + ' ' + FileName + LineEnding,
                                 E.Message,
                                 [fsourRetry, fsourSkip, fsourAbort],
                                 fsourRetry, fsourSkip) of
                  fsourRetry:
                    bRetryRead := True;
                  fsourAbort:
                    AbortOperation();
                  fsourSkip:
                    Exit(False);
                end; // case
              end;
          end;
        until not bRetryRead;

        with FStatistics do
        begin
          CurrentFileDoneBytes := CurrentFileDoneBytes + BytesRead;
          DoneBytes := DoneBytes + BytesRead;

          UpdateStatistics(FStatistics);
        end;

        CheckOperationState; // check pause and stop
      end; // while

      Result := True;
    end;
  finally
    FreeMem(Buffer);
    HashFinal(Context, FileHash);
    if Handle <> feInvalidHandle then
    begin
      FileClose(Handle);
    end;
    if Result then
    begin
      Result:= SameText(Hash, FileHash);
      if not Result then
      begin
        case AskQuestion(rsMsgVerify, rsMsgVerifyWrong + LineEnding + FileName,
                         [fsourSkip, fsourAbort],
                         fsourAbort, fsourSkip) of
          fsourAbort:
            AbortOperation();
        end; // case
      end;
    end;
  end;
end;

function TFileSystemOperationHelper.CompareFiles(const FileName1, FileName2: String;
  Size: Int64): Boolean;
const
  BLOCK_SIZE = $20000;
  BUF_LEN = 1024 * 1024 * 8;
var
  Count: Int64;
  Buffer1, Buffer2: PByte;
  Aligned1, Aligned2: PByte;
  File1, File2: TFileStreamUAC;
begin
  Buffer1:= GetMem(BUF_LEN * 2);
  Buffer2:= GetMem(BUF_LEN * 2);
  try
    if (Buffer1 = nil) or (Buffer2 = nil) then
      raise EOutOfMemory.Create(SOutOfMemory);

    Aligned1:= Align(Buffer1, BLOCK_SIZE);
    Aligned2:= Align(Buffer2, BLOCK_SIZE);
    try
      File1 := TFileStreamUAC.Create(FileName1, fmOpenRead or fmShareDenyWrite or fmOpenSync or fmOpenDirect);
      try
        File2 := TFileStreamUAC.Create(FileName2, fmOpenRead or fmShareDenyWrite or fmOpenSync or fmOpenDirect);
        try
          FStatistics.CurrentFileDoneBytes:= 0;

          repeat
            if Size - FStatistics.CurrentFileDoneBytes <= BUF_LEN then
              Count := Size - FStatistics.CurrentFileDoneBytes
            else begin
              Count := BUF_LEN;
            end;

            File1.ReadBuffer(Aligned1^, Count);
            File2.ReadBuffer(Aligned2^, Count);

            if (Count <> BUF_LEN) then
              Result := CompareMem(Aligned1, Aligned2, Count)
            else begin
              Result := CompareDWord(Aligned1^, Aligned2^, Count div SizeOf(Dword)) = 0;
            end;

            with FStatistics do
            begin
              DoneBytes += Count;
              CurrentFileDoneBytes += Count;
              UpdateStatistics(FStatistics);
            end;

            CheckOperationState; // check pause and stop

          until not Result or (FStatistics.CurrentFileDoneBytes >= Size);
        finally
          File2.Free;
        end;
      finally
        File1.Free;
      end;
    except
      on E: Exception do
      begin
        if E is EFileSourceOperationAborting then
          raise;

        case AskQuestion(rsMsgVerify, E.Message,
                         [fsourSkip, fsourAbort],
                         fsourAbort, fsourSkip) of
          fsourAbort:
            AbortOperation();
          fsourSkip:
            Exit(False);
        end; // case
      end;
    end;
  finally
    if Assigned(Buffer1) then FreeMem(Buffer1);
    if Assigned(Buffer2) then FreeMem(Buffer2);
  end;
end;

procedure TFileSystemOperationHelper.CountStatistics(aNode: TFileTreeNode);
  procedure CountNodeStatistics(aNode: TFileTreeNode);
  var
    aFileAttrs: TFileAttributesProperty;
    i: Integer;
  begin
    aFileAttrs := aNode.TheFile.AttributesProperty;

    with FStatistics do
    begin
      if aFileAttrs.IsDirectory then
      begin
        // No statistics for directory.
        // Go through subdirectories.
        for i := 0 to aNode.SubNodesCount - 1 do
          CountNodeStatistics(aNode.SubNodes[i]);
      end
      else if aFileAttrs.IsLink then
      begin
        // Count only not-followed links.
        if aNode.SubNodesCount = 0 then
          DoneFiles := DoneFiles + 1
        else
          // Count target of link.
          CountNodeStatistics(aNode.SubNodes[0]);
      end
      else
      begin
        // Count files.
        DoneFiles := DoneFiles + 1;
        DoneBytes := DoneBytes + aNode.TheFile.Size;
      end;
    end;
  end;

begin
  CountNodeStatistics(aNode);
  UpdateStatistics(FStatistics);
end;

end.
