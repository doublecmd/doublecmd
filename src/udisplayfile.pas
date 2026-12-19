unit uDisplayFile;

{$mode objfpc}{$H+}

interface

uses
  Classes, SysUtils, Graphics,
  uFile;

type

  TDisplayItemPtr = Pointer;

  TBusyState = (bsProp, bsTag);
  TDisplayFileBusy = set of TBusyState;

  {en
     Describes the file displayed in the file view.
  }

  { TDisplayFile }

  TDisplayFile = class

  private
    FFSFile: TFile;          //<en reference to file source's file
    FDisplayItem: TDisplayItemPtr; //<en Item that displays this file (for example Node in a tree).

    // Other properties.
    FTag: PtrInt;            //<en File view related info
    FSelected: Boolean;      //<en If is selected
    FBusy: TDisplayFileBusy; //<en File properties is busy
    FIcon: TBitmap;          //<en File icon (local cache)
    FIconID: PtrInt;         //<en Icon ID for PixmapManager
    FIconOverlayID: PtrInt;  //<en Overlay icon ID for PixmapManager
    FTextColor: TColor;      //<en Text color in file list
    {en
       Used to indicate that the file has been recently updated.
       Value goes from 100 to 0. 0 - not recently updated, 100 - just updated.
    }
    FRecentlyUpdatedPct: Integer;

    // Cache of displayed strings.
    FDisplayStrings: TStringList;
    FDisplayName: String;
    FDisplayNameNoExt: String;
    FDisplayExt: String;
    FSortKeys: Pointer;
    procedure SetIcon(AValue: TBitmap);
    procedure SetDisplayName(const AName: String);

  public
    {en
       @param(ReferenceFile
              Reference file source file that will be associated with this display file.
              The TDisplayFile takes ownership and will destroy the FS file.)
    }
    constructor Create(ReferenceFile: TFile); virtual reintroduce;

    destructor Destroy; override;

    {en
       Creates an identical copy of the object (as far as object data is concerned).
       @param(NewReferenceFile
              FS file to assign as the reference file (possibly a clone too).)
    }
    function Clone(NewReferenceFile: TFile): TDisplayFile;
    {en
       Creates an identical copy of the object (as far as object data is concerned).
       @param(CloneFSFile
              If @false then the reference FS file must be later manually assigned.
              Also, if @false DisplayStrings are not cloned.)
    }
    function Clone(CloneFSFile: Boolean): TDisplayFile; virtual;

    procedure CloneTo(AFile: TDisplayFile); virtual;

    property FSFile: TFile read FFSFile write FFSFile;
    property DisplayItem: TDisplayItemPtr read FDisplayItem write FDisplayItem;
    property Selected: Boolean read FSelected write FSelected;
    property Icon: TBitmap read FIcon write SetIcon;
    property IconID: PtrInt read FIconID write FIconID;
    property IconOverlayID: PtrInt read FIconOverlayID write FIconOverlayID;
    property TextColor: TColor read FTextColor write FTextColor;
    property DisplayStrings: TStringList read FDisplayStrings;
    property DisplayName: String read FDisplayName write SetDisplayName;
    property DisplayNameNoExt: String read FDisplayNameNoExt;
    property DisplayExt: String read FDisplayExt;
    property RecentlyUpdatedPct: Integer read FRecentlyUpdatedPct write FRecentlyUpdatedPct;
    property Busy: TDisplayFileBusy read FBusy write FBusy;
    property Tag: PtrInt read FTag write FTag;
    {en
       Set by the file sorter only while it sorts a list (macOS: the names
       as CFStrings, so they are not made again for every comparison).
    }
    property SortKeys: Pointer read FSortKeys write FSortKeys;

  end;

  { TDisplayFiles }

  TDisplayFiles = class

  private
    FList: TFPList;
    FOwnsObjects: Boolean;

  protected
    function GetCount: Integer;
    procedure SetCount(Count: Integer);

    function Get(Index: Integer): TDisplayFile;
    procedure Put(Index: Integer; AFile: TDisplayFile);

  public
    constructor Create(AOwnsObjects: Boolean = True); virtual;
    destructor Destroy; override;

    {en
       Create a list with cloned files.
       @param(CloneFSFiles
              If @true automatically clones all FS reference files too.
              If @false does not clone reference files and some properties
              that are affected by reference FS files.)
    }
    function Clone(CloneFSFiles: Boolean): TDisplayFiles; virtual;
    procedure CloneTo(Files: TDisplayFiles; CloneFSFiles: Boolean); virtual;

    function Add(AFile: TDisplayFile): Integer;
    procedure Clear;
    procedure Delete(Index: Integer);
    function Find(AFile: TDisplayFile): Integer;
    procedure Remove(AFile: TDisplayFile);

    property Count: Integer read GetCount write SetCount;
    property Items[Index: Integer]: TDisplayFile read Get write Put; default;
    property List: TFPList read FList;
    property OwnsObjects: Boolean read FOwnsObjects write FOwnsObjects;

  end;

implementation

procedure TDisplayFile.SetIcon(AValue: TBitmap);
begin
  FIcon.Free;
  FIcon:= AValue;
end;

// TFile and TDisplayFile each perform their respective functions.
// in TDisplayFile, `Extension` and `NameNoExt` no longer depend on TFile.
// display-related adjustments are made based on factors such as whether the
// item is a directory.
procedure TDisplayFile.SetDisplayName(const AName: String);

  function isDir: Boolean; inline;
  begin
    Result:= Assigned(FSFile);
    if NOT Result then
      Exit;
    Result:= FSFile.IsDirectory or FSFile.IsLinkToDirectory or FSFile.IsSpecial;
    if NOT Result then
      Exit;
    {$IFDEF DARWIN}
    Result:= NOT FSFile.MacOSSpecificProperty.IsPackage;
    if NOT Result then
      Exit;
    {$ENDIF}
    Result:= True;
  end;

begin
  if (AName = EmptyStr) and Assigned(FSFile) then
    FDisplayName:= FSFile.Name
  else
    FDisplayName:= AName;

  if isDir then begin
    FDisplayExt:= '';
    FDisplayNameNoExt:= FDisplayName;
  end else begin
    TFile.SplitIntoNameAndExtension(FDisplayName, FDisplayNameNoExt, FDisplayExt);
  end;
end;

constructor TDisplayFile.Create(ReferenceFile: TFile);
begin
  FTag := -1;
  FIconID := -1;
  FIconOverlayID := -1;
  FTextColor := clNone;
  FFSFile := ReferenceFile;
  FDisplayStrings := TStringList.Create;
end;

destructor TDisplayFile.Destroy;
begin
  inherited Destroy;
  FDisplayStrings.Free;
  FSFile.Free;
  FIcon.Free;
end;

function TDisplayFile.Clone(NewReferenceFile: TFile): TDisplayFile;
begin
  Result := TDisplayFile.Create(NewReferenceFile);
  CloneTo(Result);
end;

function TDisplayFile.Clone(CloneFSFile: Boolean): TDisplayFile;
var
  AFile: TFile;
begin
  if CloneFSFile then
    AFile := FSFile.Clone
  else
    AFile := nil;
  Result := TDisplayFile.Create(AFile);
  CloneTo(Result);
end;

procedure TDisplayFile.CloneTo(AFile: TDisplayFile);
begin
  if Assigned(AFile) then
  begin
    AFile.FSelected := FSelected;
    AFile.FIconID := FIconID;
    AFile.FIconOverlayID := FIconOverlayID;
    AFile.FTextColor := FTextColor;

    if (FIcon = nil) then
      AFile.Icon:= nil
    else begin
      AFile.Icon:= TBitmap.Create;
      AFile.FIcon.Assign(FIcon);
    end;

    if Assigned(AFile.FFSFile) then
      AFile.FDisplayStrings.AddStrings(FDisplayStrings);

    AFile.FDisplayExt:= FDisplayExt;
    AFile.FDisplayName:= FDisplayName;
    AFile.FDisplayNameNoExt:= FDisplayNameNoExt;
  end;
end;

// ----------------------------------------------------------------------------

constructor TDisplayFiles.Create(AOwnsObjects: Boolean = True);
begin
  inherited Create;
  FOwnsObjects := AOwnsObjects;
  FList := TFPList.Create;
end;

destructor TDisplayFiles.Destroy;
begin
  Clear;
  FreeAndNil(FList);
  inherited Destroy;
end;

function TDisplayFiles.Clone(CloneFSFiles: Boolean): TDisplayFiles;
begin
  Result := TDisplayFiles.Create(FOwnsObjects);
  CloneTo(Result, CloneFSFiles);
end;

procedure TDisplayFiles.CloneTo(Files: TDisplayFiles; CloneFSFiles: Boolean);
var
  i: Integer;
begin
  for i := 0 to FList.Count - 1 do
  begin
    Files.Add(Get(i).Clone(CloneFSFiles));
  end;
end;

function TDisplayFiles.GetCount: Integer;
begin
  Result := FList.Count;
end;

procedure TDisplayFiles.SetCount(Count: Integer);
begin
  FList.Count := Count;
end;

function TDisplayFiles.Add(AFile: TDisplayFile): Integer;
begin
  Result := FList.Add(AFile);
end;

procedure TDisplayFiles.Clear;
var
  i: Integer;
  p: Pointer;
begin
  if FOwnsObjects then
  begin
    for i := 0 to FList.Count - 1 do
    begin
      p := FList.Items[i];
      TDisplayFile(p).Free;
    end;
  end;

  FList.Clear;
end;

procedure TDisplayFiles.Delete(Index: Integer);
begin
  if FOwnsObjects then
    TDisplayFile(FList.Items[Index]).Free;
  FList.Delete(Index);
end;

function TDisplayFiles.Find(AFile: TDisplayFile): Integer;
begin
  Result := FList.IndexOf(AFile);
end;

procedure TDisplayFiles.Remove(AFile: TDisplayFile);
var
  i: Integer;
begin
  i := Find(AFile);
  if i >= 0 then
    Delete(i);
end;

function TDisplayFiles.Get(Index: Integer): TDisplayFile;
begin
  Result := TDisplayFile(FList.Items[Index]);
end;

procedure TDisplayFiles.Put(Index: Integer; AFile: TDisplayFile);
begin
  FList.Items[Index] := AFile;
end;

end.

