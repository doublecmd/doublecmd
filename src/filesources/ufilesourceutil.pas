unit uFileSourceUtil;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils,
  uThreadCoordinator, KASPathEdit,
  uFileSource, uFileView, uFile, uFileSourceOperationTypes,
  uFileSourceSetFilePropertyOperation;

{en
   Decides what should be done when user chooses a file in a file view.
   This function may add/remove a file source from the view,
   change path, execute a file or a command, etc.
}
procedure ChooseFile(aFileView: TFileView; aFileSource: IFileSource; aFile: TFile);

{en
   Checks if choosing the given file will change to another file source,
   and adds this new file source to the view if it does.
   @returns @true if the file matched any rules and a new file source was created,
            @false otherwise, which means no action was taken.
}
function ChooseFileSource(aFileView: TFileView; aFileSource: IFileSource; aFile: TFile): Boolean; overload;

function ParseFileSource(var aPath: String; const CurrentFileSource: IFileSource = nil): IFileSource;

function ChooseFileSource(aFileView: TFileView; const aPath: String; bLocal: Boolean = False): Boolean; overload;

function FindVfsPluginFileSource(const plugin: String): IFileSource;

function ChooseArchive(aFileView: TFileView; aFileSource: IFileSource; aFile: TFile; bForce: Boolean = False): Boolean;

function ChooseSpecialFile(aFile: TFile): Boolean;

procedure ChooseSymbolicLink(aFileView: TFileView; aFile: TFile);

procedure SetFileSystemPath(aFileView: TFileView; aPath: String);

function RenameFile(aFileSource: IFileSource; const aFile: TFile;
                    const NewFileName: String; Interactive: Boolean; Reload: Boolean): TSetFilePropertyResult;

function CreateDirectoryFromFile(
  const targetFS: IFileSource;
  const targetPath: String;
  const sourceFS: IFileSource;
  const sourceFile: TFile ): Boolean;

function CreateDirectory(const fs: IFileSource; const path: String): Boolean;

function FileExists(const fs: IFileSource; const path: String): Boolean; overload;
function DirectoryExists(const fs: IFileSource; const path: String): Boolean; overload;
function FileOrDirExists(const fs: IFileSource; const path: String): Boolean; overload;

type
  TAsyncFileSystemEntryExistsParam = class
    owner: TComponent;
    fs: IFileSource;
    path: String;
    options: TFileSourceExistsOptions;
    callback: TThreadObjectParamMethod;
    exists: Boolean;
  end;

  { TAsyncFileSourceProcessor }

  TAsyncFileSourceProcessor = class
  private
    procedure existAction(const objParam: TObject);
  public
    class procedure GetFilesAtPath(const Source: IFileSource; Request: TUpdateFileListParam);
    class procedure exists(const param: TAsyncFileSystemEntryExistsParam); overload;
    class procedure exists(
      const fs: IFileSource;
      const path: String;
      const options: TFileSourceExistsOptions;
      const callback: TThreadObjectParamMethod); overload;
    class procedure fileExists(const fs: IFileSource; const path: String; const callback: TThreadObjectParamMethod);
    class procedure directoryExists(const fs: IFileSource; const path: String; const callback: TThreadObjectParamMethod);
    class procedure fileOrDirExists(const fs: IFileSource; const path: String; const callback: TThreadObjectParamMethod);
  end;

function GetSuitableFileName(const fs: IFileSource; const f: TFile): String;

function isCompatibleFileSourceForCopyOperation( fs1: IFileSource; fs2: IFileSource ): Boolean;

implementation

uses
  LCLProc, FileUtil,
  fFileExecuteYourSelf, uGlobs, uShellExecute, uFindEx, uDebug,
  uOSUtils, uShowMsg, uLng, uVfsModule, DCOSUtils, DCStrUtils, uFileProcs,
  uFileSourceManager,
  uFileSourceOperation,
  uFileSourceExecuteOperation,
  uVfsFileSource,
  uFileSourceProperty,
  uFileSystemFileSource,
  uFileSystemUtil,
  uWfxPluginFileSource,
  uArchiveFileSourceUtil,
  uFileSourceOperationMessageBoxesUI,
  uFileProperty, URIParser,
  WcxPlugin, uWcxModule, uHash, uSuperUser
{$IFDEF DARWIN}
  , uDarwinFinderModel, uDarwinFileView
{$ENDIF}
  ;

procedure ChooseFile(aFileView: TFileView; aFileSource: IFileSource;
  aFile: TFile);
var
  Index, PathIndex: Integer;
  sCmd, sParams, sStartPath: String;
  Operation: TFileSourceExecuteOperation = nil;
  aFileCopy: TFile = nil;
begin
  // First test for file sources.
  if ChooseFileSource(aFileView, aFileSource, aFile) then
    Exit;

  // For now work only for local files.
  if aFileView.FileSource.Properties * [fspDirectAccess, fspLinksToLocalFiles] <> [] then
  begin
    // Now test if exists Open command in "extassoc.xml" :)
    if gExts.GetExtActionCmd(aFile, 'open', sCmd, sParams, sStartPath) then
    begin
      try
        // Resolve filename here since ProcessExtCommandFork doesn't do it (as of 2017)
        // The limitation is that only one file will be opened on a FileSource of links
        if fspLinksToLocalFiles in aFileView.FileSource.Properties then
        begin
          aFileCopy := aFile.Clone;
          aFileView.FileSource.GetLocalName(aFileCopy);
        end;

        if ProcessExtCommandFork(sCmd,sParams,sStartPath,aFileCopy) then
          Exit;
      finally
        FreeAndNil(aFileCopy);
      end;
    end;
    if (fsoCalcChecksum in aFileView.FileSource.GetOperationsTypes) and FileExtIsHash(aFile.Extension) then
    begin
      ProcessExtCommandFork('cm_CheckSumVerify');
      Exit;
    end;
  end;

  if (fsoExecute in aFileView.FileSource.GetOperationsTypes) then
    try
      aFileCopy := aFile.Clone;
      Operation := aFileView.FileSource.CreateExecuteOperation(
                        aFileCopy,
                        aFileView.CurrentPath,
                        'open') as TFileSourceExecuteOperation;

      if Assigned(Operation) then
        begin
          Operation.Execute;
          case Operation.ExecuteOperationResult of
          fseorError:
            begin
              // Show error message
              if Length(Operation.ResultString) = 0 then
                msgError(rsMsgErrEOpen)
              else
                msgError(Operation.ResultString);
            end;
          fseorYourSelf:
            begin
              // Copy out file to temp file system and execute
              if not ShowFileExecuteYourSelf(aFileView, aFile, False) then
                DCDebug('Execution error!');
            end;
          fseorWithAll:
            begin
              // Copy out all files to temp file system and execute chosen
              if not ShowFileExecuteYourSelf(aFileView, aFile, True) then
                DCDebug('Execution error!');
            end;
          fseorSymLink:
            begin
              // change directory to new path (returned in Operation.ResultString)
              DCDebug('Change directory to ', Operation.ResultString);
              with aFileView do
              begin
                // If path is URI
                Index:= Pos('://', Operation.ResultString);
                PathIndex:= Pos(PathDelim, Operation.ResultString);
                if (Index > 0) and ((PathIndex > Index) or (PathIndex = 0)) then
                  ChooseFileSource(aFileView, Operation.ResultString)
                else if (FileSource.IsClass(TFileSystemFileSource)) or
                        (mbSetCurrentDir(ExcludeTrailingPathDelimiter(Operation.ResultString)) = False) then
                begin
                  // Simply change path
                  CurrentPath:= Operation.ResultString;
                end
                else begin
                  // Get a new filesystem file source
                  AddFileSource(TFileSystemFileSource.GetFileSource, Operation.ResultString);
                end;
              end;
            end;
          end; // case
        end; // assigned
    finally
      FreeAndNil(aFileCopy);
      FreeAndNil(Operation);
    end;
end;

function FindVfsPluginFileSource(const plugin: String): IFileSource;
var
  VfsModule: TVfsModule;
begin
  if plugin.IsEmpty then begin
    Result := TVfsFileSource.Create(gWFXPlugins);
    Exit;
  end;

  // Check if there is a registered WFX plugin by file system root name.
  Result := FileSourceManager.Find(TWfxPluginFileSource, 'wfx://' + plugin);
  if Assigned(Result) then
    Exit;

  Result := TWfxPluginFileSource.CreateByRootName(plugin);
  if Assigned(Result) then
    Exit;

  // Check if there is a registered Vfs module by file system root name.
  VfsModule:= gVfsModuleList.VfsModule[plugin];
  if NOT Assigned(VfsModule) then
    Exit;

  Result := FileSourceManager.Find(VfsModule.FileSourceClass, VfsModule.Address);
  if Assigned(Result) then
    Exit;

  Result := VfsModule.FileSourceClass.Create;
end;

function ChooseFileSource(aFileView: TFileView; aFileSource: IFileSource;
  aFile: TFile): Boolean;
var
  FileSource: IFileSource;
begin
  Result := False;

  if ChooseArchive(aFileView, aFileSource, aFile) then
    Exit(True);

  if ChooseSpecialFile(aFile) then
    Exit(True);

  // Work only for TVfsFileSource.
  if aFileView.FileSource.IsClass(TVfsFileSource) then
  begin
    // Check if there is a registered WFX plugin by file system root name.
    FileSource := FindVfsPluginFileSource(aFile.Name);
    if Assigned(FileSource) then
    begin
      aFileView.AddFileSource(FileSource, FileSource.GetRootDir);
      Exit(True);
    end;
  end;
end;

function ParseFileSource(var aPath: String; const CurrentFileSource: IFileSource = nil): IFileSource;
var
  URI: TURI;
  aFileSourceClass: TFileSourceClass;
begin
  aFileSourceClass:= gVfsModuleList.GetFileSource(aPath);
  // If found special FileSource for path
  if Assigned(aFileSourceClass) then
    begin
      // If path is URI
      if Pos('://', aPath) > 0 then
        begin
          URI:= ParseURI(aPath);
          aPath:= NormalizePathDelimiters(URI.Path + URI.Document);
          aPath:= IncludeTrailingPathDelimiter(aPath);
          Result:= FileSourceManager.Find(aFileSourceClass,
                                              URI.Protocol + '://' + URI.Host,
                                              not SameText(URI.Protocol, 'smb')
                                              );
          if not Assigned(Result) then
          try
            // Create new FileSource with given URI
            Result := aFileSourceClass.Create(URI);
          except
            Result := nil;
          end;
        end
      // If found FileSource is same as current then simply change path
      else if aFileSourceClass.ClassNameIs(CurrentFileSource.ClassName) then
        Result := CurrentFileSource
      // Else create new FileSource with given path
      else
        Result := aFileSourceClass.Create;
    end
  else
    Result:= nil;
end;

function ChooseFileSource(aFileView: TFileView; const aPath: String;
  bLocal: Boolean): Boolean;
var
  RemotePath: String;
  FileSource: IFileSource;
begin
  Result:= True;
  RemotePath:= aPath;
  FileSource:= ParseFileSource(RemotePath, aFileView.FileSource);
  // If found special FileSource for path
  if Assigned(FileSource) then
    begin
      // If path is URI
      if RemotePath <> aPath then
        aFileView.AddFileSourceInNewThread(FileSource, RemotePath)
      // If found FileSource is same as current then simply change path
      else if aFileView.FileSource.Equals(FileSource) then
        aFileView.SetCurrentPathInNewThread(aPath)
      // Else create new FileSource with given path
      else
        aFileView.AddFileSourceInNewThread(FileSource, aPath);
    end
  // If current FileSource has address
  else if bLocal and (Length(aFileView.CurrentAddress) > 0) then
     aFileView.SetCurrentPathInNewThread(aPath)
  // Else use FileSystemFileSource
  else
    begin
      SetFileSystemPath(aFileView, aPath);
      Result:= mbSetCurrentDir(aPath);
    end;
end;

function ChooseArchive(aFileView: TFileView; aFileSource: IFileSource;
  aFile: TFile; bForce: Boolean): Boolean;
var
  FileSource: IFileSource;
begin
  try
    // Check if there is a ArchiveFileSource for possible archive.
    FileSource := GetArchiveFileSource(aFileSource, aFile, EmptyStr, bForce, False);
  except
    on E: Exception do
    begin
      if (E is EWcxModuleException) and (EWcxModuleException(E).ErrorCode = E_HANDLED) then
        Exit(True);
      if not bForce then
      begin
        msgError(E.Message + LineEnding + aFile.FullPath);
        Exit(True);
      end;
    end;
  end;

  if Assigned(FileSource) then
  begin
    if not mbCompareFileNames(aFileView.CurrentPath, aFile.Path) then
    begin
      if aFileSource.Properties * [fspDirectAccess, fspLinksToLocalFiles] <> [] then
        SetFileSystemPath(aFileView, aFile.Path);
    end;
    aFileView.AddFileSource(FileSource, FileSource.GetRootDir);
    Exit(True);
  end;

  Result := False;
end;

// todo:
// currently, there's only one special use case, which is simply hardcoded.
// if the number increases, it will be refactored into a registration-based model.
function ChooseSpecialFile(aFile: TFile): Boolean;
begin
  Result:= False;
{$IFDEF DARWIN}
  if aFile.Extension = 'savedSearch' then begin
    TDarwinFinderModelUtil.searchFilesBySavedSearch(
      aFile.FullPath,
      @darwinSearchResultHandler.onSearchSavedSearchComplete );
    Result:= True;
  end;
{$ENDIF}
end;

procedure ChooseSymbolicLink(aFileView: TFileView; aFile: TFile);
var
  sPath: String;
  LastError: Integer;
  SearchRec: TSearchRecEx;
begin
  if not aFileView.FileSource.IsClass(TFileSystemFileSource) then
  begin
    aFileView.ChangePathToChild(aFile);
    Exit;
  end;

  sPath:= aFileView.CurrentPath + IncludeTrailingPathDelimiter(aFile.Name);
  try
    LastError:= FindFirstEx(sPath + AllFilesMask, 0, SearchRec);
    if (LastError = 0) then
      begin
        with aFileView do
        CurrentPath := CurrentPath + IncludeTrailingPathDelimiter(aFile.Name);
      end
    else if AccessDenied(LastError) then
      begin
        sPath:= ReadSymLink(aFile.FullPath);
        if sPath <> EmptyStr then
          aFileView.CurrentPath := IncludeTrailingPathDelimiter(GetAbsoluteFileName(aFileView.CurrentPath, sPath))
        else
          msgError(Format(rsMsgChDirFailed, [aFile.FullPath]));
      end
    else begin
      aFileView.ChangePathToChild(aFile);
    end;
  finally
    FindCloseEx(SearchRec);
  end;
end;

procedure SetFileSystemPath(aFileView: TFileView; aPath: String);
begin
  with aFileView do
  begin
    if TFileSystemFileSource.ClassNameIs(FileSource.ClassName) then
      SetCurrentPathInNewThread(aPath)
    else
      AddFileSourceInNewThread(TFileSystemFileSource.GetFileSource, aPath);
  end;
end;

function RenameFile(aFileSource: IFileSource; const aFile: TFile;
  const NewFileName: String; Interactive: Boolean; Reload: Boolean): TSetFilePropertyResult;
var
  aFiles: TFiles = nil;
  Operation: TFileSourceSetFilePropertyOperation = nil;
  NewProperties: TFileProperties;
  UserInterface: TFileSourceOperationMessageBoxesUI = nil;
begin
  Result:= sfprError;

  if fsoSetFileProperty in aFileSource.GetOperationsTypes then
  begin
    FillByte(NewProperties, SizeOf(NewProperties), 0);
    NewProperties[fpName] := TFileNameProperty.Create(NewFileName);
    try
      aFiles := TFiles.Create(aFile.Path);
      aFiles.Add(aFile.Clone);

      Operation := aFileSource.CreateSetFilePropertyOperation(
                     aFiles,
                     NewProperties) as TFileSourceSetFilePropertyOperation;

      if Assigned(Operation) then
      begin
        Operation.Reload:= Reload;
        // Only if the operation can change file name.
        if fpName in Operation.SupportedProperties then
        begin
          Operation.SkipErrors := not Interactive;

          if Interactive then
          begin
            UserInterface := TFileSourceOperationMessageBoxesUI.Create;
            Operation.AddUserInterface(UserInterface);
          end;

          Operation.Execute;
          case Operation.Result of
            fsorFinished: Result:= sfprSuccess;
            fsorAborted: Result:= sfprSkipped;
          end;
        end;
      end;

    finally
      FreeAndNil(NewProperties[fpName]);
      FreeAndNil(Operation);
      FreeAndNil(UserInterface);
      FreeAndNil(aFiles);
    end;
  end;
end;


procedure internalCopyAttrToFile(const path: String; const templateFile: TFile);
begin
  if templateFile.AttributesProperty.IsNativeAttributes then
    mbFileSetAttr( path, templateFile.Attributes );
  FileSetTime( path, templateFile );
end;

function internalCreateDirByCopyInOperationFromFile(
  const targetFS: IFileSource;
  const targetPath: String;
  const templateFile: TFile ): Boolean;
var
  files: TFiles = nil;
  operation: TFileSourceOperation = nil;
  tempDir: String;
  tempPath: String;
begin
  tempDir:= GetTempName( GetTempFolderDeletableAtTheEnd, EmptyStr );
  tempPath:= tempDir + PathDelim + GetLastDir(targetPath);
  Result:= mbForceDirectory( tempPath );
  if NOT Result then
    Exit;

  if Assigned(templateFile) then
    internalCopyAttrToFile( tempPath, templateFile );

  try
    files:= TFiles.Create(tempDir);
    files.Add(TFileSystemFileSource.CreateFileFromFile(tempPath));
    operation:= targetFS.CreateCopyInOperation(
      TFileSystemFileSource.GetFileSource,
      files,
      GetParentDir(targetPath));
    operation.Execute;
  finally
    files.Free;
    operation.Free;
    DeleteDirectory(tempDir, False);
  end;
end;

function internalCreateDirDirectlyFromFile(
  const targetFS: IFileSource;
  const targetPath: String;
  const sourceFS: IFileSource;
  const sourceFile: TFile ): Boolean;
var
  realPath: String;
begin
  Result:= targetFS.CreateDirectory( targetPath );
  if NOT Result then
    Exit;
  realPath:= targetFS.GetRealPath( targetPath );
  if fspDirectAccess in sourceFS.Properties then
    mbFileCopyAttr( sourceFile.FullPath, realPath, CopyAttributesOptionCopyAll )
  else
    internalCopyAttrToFile( realPath, sourceFile );
end;

function CreateDirectoryFromFile(
  const targetFS: IFileSource;
  const targetPath: String;
  const sourceFS: IFileSource;
  const sourceFile: TFile ): Boolean;
begin
  if fspDirectAccess in targetFS.Properties then
    Result:= internalCreateDirDirectlyFromFile( targetFS, targetPath, sourceFS, sourceFile )
  else
    Result:= internalCreateDirByCopyInOperationFromFile( targetFS, targetPath, sourceFile );
end;


// for FileSources that don't support CreateDirectory(), try CreateCopyInOperation
function CreateDirectory(const fs: IFileSource; const path: String): Boolean;
begin
  Result:= fs.CreateDirectory(path);
  if Result then
    Exit;

  internalCreateDirByCopyInOperationFromFile(fs, path, nil);
end;

function FileExists(const fs: IFileSource; const path: String): Boolean;
var
  ret: TFileSourceExistsResult;
begin
  ret:= fs.FileSystemEntryExists(
    path,
    [TFileSourceExistsOption.needFile] );
  // treat notSupported as existing, maintaining compatibility with
  // the previous TFileSource.FileSystemEntryExists().
  Result:= ret <> TFileSourceExistsResult.notExist;
end;

function DirectoryExists(const fs: IFileSource; const path: String): Boolean;
var
  ret: TFileSourceExistsResult;
begin
  ret:= fs.FileSystemEntryExists(
    path,
    [TFileSourceExistsOption.needDir] );
  // treat notSupported as existing, maintaining compatibility with
  // the previous TFileSource.FileSystemEntryExists().
  Result:= ret <> TFileSourceExistsResult.notExist;
end;

function FileOrDirExists(const fs: IFileSource; const path: String): Boolean;
var
  ret: TFileSourceExistsResult;
begin
  ret:= fs.FileSystemEntryExists(
    path,
    [TFileSourceExistsOption.needFile, TFileSourceExistsOption.needDir] );
  // treat notSupported as existing, maintaining compatibility with
  // the previous TFileSource.FileSystemEntryExists().
  Result:= ret <> TFileSourceExistsResult.notExist;
end;

function GetSuitableFileName(const fs: IFileSource; const f: TFile): String;
begin
  Result:= f.Name;
  if Result = EmptyStr then
    Result:= fs.GetDisplayFileName( f );
end;

function isCompatibleFileSourceForCopyOperation(fs1: IFileSource; fs2: IFileSource): Boolean;
begin
  Result:= (fsoCopy in fs1.GetOperationsTypes) and
           (fsoCopy in fs2.GetOperationsTypes) and
           fs1.Equals(fs1) and
           SameText(fs1.GetCurrentAddress, fs2.GetCurrentAddress);
end;

// The dialog or header can disappear while the file source is blocked.
// Only the synchronized callback may access the edit control.
type
  TPathLookup = class
    Source: IFileSource;
    Request: TUpdateFileListParam;
    Files: TStringList;
    procedure Execute;
    procedure Deliver;
    destructor Destroy; override;
  end;

procedure TPathLookup.Execute;
begin
  Files:= Source.GetFilesForPathAndType(Request.basePath, Request.objectTypes, Request.sortType);
end;

procedure TPathLookup.Deliver;
begin
  Request.fileList:= Files;
  Files:= nil;
  Request.callback(Request);
end;

destructor TPathLookup.Destroy;
begin
  Files.Free;
  Request.Free;
  inherited Destroy;
end;

class procedure TAsyncFileSourceProcessor.GetFilesAtPath(const Source: IFileSource; Request: TUpdateFileListParam);
var
  Lookup: TPathLookup;
  Task: TBGTask;
begin
  Lookup:= TPathLookup.Create;
  Lookup.Source:= Source;
  Lookup.Request:= Request;
  Task:= TBGTask.Create(Request.owner, nil, Lookup);
  Task.onExecute:= @Lookup.Execute;
  Task.onFinishedUI:= @Lookup.Deliver;
  BGManager.background(Task);
end;

{ TAsyncFileSourceProcessor }

procedure TAsyncFileSourceProcessor.existAction(const objParam: TObject);
var
  param: TAsyncFileSystemEntryExistsParam absolute objParam;
  ret: TFileSourceExistsResult;
begin
  ret:= param.fs.FileSystemEntryExists(param.path, param.options);
  // treat notSupported as existing, maintaining compatibility with
  // the previous TFileSource.FileSystemEntryExists().
  param.exists:= ret <> TFileSourceExistsResult.notExist;
end;

class procedure TAsyncFileSourceProcessor.exists(const param: TAsyncFileSystemEntryExistsParam);
var
  task: TBGTask;
begin
  task:= TBGTask.Create(param.owner, @self.existAction, param);
  task.onFinishedUIWithData:= param.callback;
  task.forceCurrentThread:= NOT gListFilesInThread;
  BGManager.background(task);
end;

class procedure TAsyncFileSourceProcessor.exists(
  const fs: IFileSource;
  const path: String;
  const options: TFileSourceExistsOptions;
  const callback: TThreadObjectParamMethod);
var
  param: TAsyncFileSystemEntryExistsParam;
begin
  param:= TAsyncFileSystemEntryExistsParam.Create;
  param.owner:= TComponent( TMethod(callback).Data );
  param.fs:= fs;
  param.path:= path;
  param.options:= options;
  param.callback:= callback;
  exists(param);
end;

class procedure TAsyncFileSourceProcessor.fileExists(
  const fs: IFileSource;
  const path: String;
  const callback: TThreadObjectParamMethod);
begin
  exists(fs, path, [TFileSourceExistsOption.needFile], callback);
end;

class procedure TAsyncFileSourceProcessor.directoryExists(
  const fs: IFileSource;
  const path: String;
  const callback: TThreadObjectParamMethod);
begin
  exists(fs, path, [TFileSourceExistsOption.needDir], callback);
end;

class procedure TAsyncFileSourceProcessor.fileOrDirExists(
  const fs: IFileSource;
  const path: String;
  const callback: TThreadObjectParamMethod);
begin
  exists(fs, path, [TFileSourceExistsOption.needFile, TFileSourceExistsOption.needDir], callback);
end;

end.
