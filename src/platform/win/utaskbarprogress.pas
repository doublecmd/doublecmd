{
   Double Commander
   -------------------------------------------------------------------------
   Progress of the file operations on the taskbar button (Windows 7+)

   This program is free software; you can redistribute it and/or modify
   it under the terms of the GNU General Public License as published by
   the Free Software Foundation; either version 2 of the License, or
   (at your option) any later version.
}
unit uTaskbarProgress;

{$mode delphi}{$H+}

interface

uses
  Windows;

{en Shows the average progress of all file operations on the taskbar button.
    Green: running, yellow: all paused, red: an operation waits for an answer.
    Removes the progress if there is no operation or AEnabled is False.
    AWindow is the main window. Has to be called from the main thread. }
procedure UpdateTaskbarProgress(AWindow: HWND; AEnabled: Boolean);

implementation

uses
  SysUtils, ActiveX, ComObj, Math, Forms,
  uOperationsManager, uFileSourceOperation;

const
  CLSID_TaskbarList: TGUID = '{56FDF344-FD6D-11D0-958A-006097C9A090}';

  TBPF_NOPROGRESS = 0;
  TBPF_NORMAL     = 2;
  TBPF_ERROR      = 4;
  TBPF_PAUSED     = 8;

  PROGRESS_TOTAL  = 1000;
  // A colored bar has to be visible even if nothing was processed yet
  PROGRESS_ALERT_MINIMUM = 100;

type
  ITaskbarList3 = interface(IUnknown)
    ['{EA1AFB91-9E28-4B86-90E9-9E9F8A5EEFAF}']
    // ITaskbarList
    function HrInit: HRESULT; stdcall;
    function AddTab(Wnd: HWND): HRESULT; stdcall;
    function DeleteTab(Wnd: HWND): HRESULT; stdcall;
    function ActivateTab(Wnd: HWND): HRESULT; stdcall;
    function SetActiveAlt(Wnd: HWND): HRESULT; stdcall;
    // ITaskbarList2
    function MarkFullscreenWindow(Wnd: HWND; fFullscreen: BOOL): HRESULT; stdcall;
    // ITaskbarList3
    function SetProgressValue(Wnd: HWND; ullCompleted, ullTotal: QWord): HRESULT; stdcall;
    function SetProgressState(Wnd: HWND; tbpFlags: DWORD): HRESULT; stdcall;
  end;

var
  TaskbarList: ITaskbarList3 = nil;
  Unavailable: Boolean = False;
  LastState: DWORD = TBPF_NOPROGRESS;
  LastValue: Integer = -1;

function TaskbarWindow(AMainWindow: HWND): HWND;
begin
  // The button belongs to the main window if the application window is hidden
  if IsWindowVisible(Application.Handle) then
    Result:= Application.Handle
  else
    Result:= AMainWindow;
end;

function CreateTaskbarList: Boolean;
var
  Unknown: IUnknown;
begin
  if (TaskbarList = nil) and (not Unavailable) then
  try
    Unknown:= CreateComObject(CLSID_TaskbarList);
    if Supports(Unknown, ITaskbarList3, TaskbarList) then
    begin
      if Failed(TaskbarList.HrInit) then TaskbarList:= nil;
    end;
    Unavailable:= (TaskbarList = nil);
  except
    Unavailable:= True;
  end;
  Result:= Assigned(TaskbarList);
end;

procedure GetOperationsState(out AState: DWORD; out AValue: Integer);
var
  Index, QueueIndex: Integer;
  Queue: TOperationsManagerQueue;
  Item: TOperationsManagerItem;
  Paused: Integer = 0;
  Running: Integer = 0;
  Waiting: Integer = 0;
begin
  AState:= TBPF_NOPROGRESS;
  AValue:= 0;

  for QueueIndex:= 0 to OperationsManager.QueuesCount - 1 do
  begin
    Queue:= OperationsManager.QueueByIndex[QueueIndex];
    for Index:= 0 to Queue.Count - 1 do
    begin
      Item:= Queue.Items[Index];
      if Item = nil then Continue;

      case Item.Operation.State of
        fsosWaitingForFeedback: Inc(Waiting);
        fsosPausing, fsosPaused: Inc(Paused);
        // Queued and finished operations do not decide the color
        fsosNotStarted, fsosStopped: ;
        else Inc(Running);
      end;
    end;
  end;

  if OperationsManager.OperationsCount = 0 then Exit;

  AValue:= EnsureRange(Round(OperationsManager.AllProgressPoint * PROGRESS_TOTAL), 0, PROGRESS_TOTAL);

  if Waiting > 0 then
    AState:= TBPF_ERROR
  else if (Paused > 0) and (Running = 0) then
    AState:= TBPF_PAUSED
  else
    AState:= TBPF_NORMAL;

  if AState <> TBPF_NORMAL then
    AValue:= Max(AValue, PROGRESS_ALERT_MINIMUM);
end;

procedure UpdateTaskbarProgress(AWindow: HWND; AEnabled: Boolean);
var
  Wnd: HWND;
  State: DWORD = TBPF_NOPROGRESS;
  Value: Integer = 0;
begin
  if AEnabled then GetOperationsState(State, Value);

  if (State = LastState) and (Value = LastValue) then Exit;
  // Nothing was ever shown, there is nothing to remove
  if (State = TBPF_NOPROGRESS) and (LastState = TBPF_NOPROGRESS) then Exit;

  if not CreateTaskbarList then Exit;

  Wnd:= TaskbarWindow(AWindow);
  if State <> TBPF_NOPROGRESS then
    TaskbarList.SetProgressValue(Wnd, Value, PROGRESS_TOTAL);
  // Set after the value, which would switch the state back to normal
  TaskbarList.SetProgressState(Wnd, State);

  LastState:= State;
  LastValue:= Value;
end;

end.
