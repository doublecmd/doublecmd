unit uThreadCoordinator;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils;

type
  TMTStringParamMethod = procedure (const param: String) of object;

  { TMTCoordinator }

  TMTCoordinator = class
  private
    _method: TMTStringParamMethod;
    _stringParam: String;
  private
    procedure callStringParamMethodInMainThread;
  public
    procedure runInMainThread( const method: TMTStringParamMethod; const param: String );
  public
    class procedure ui( const method: TMTStringParamMethod; const param: String ); overload;
    class procedure ui( const method: TThreadMethod ); overload;
  end;


implementation

{ TMTCoordinator }

procedure TMTCoordinator.callStringParamMethodInMainThread;
begin
  _method( _stringParam );
end;

procedure TMTCoordinator.runInMainThread(
  const method: TMTStringParamMethod;
  const param: String);
begin
  _method:= method;
  _stringParam:= param;
  TThread.Synchronize( nil, @self.callStringParamMethodInMainThread );
end;

class procedure TMTCoordinator.ui(const method: TThreadMethod);
begin
  TThread.Synchronize( nil, method );
end;

class procedure TMTCoordinator.ui(
  const method: TMTStringParamMethod;
  const param: String);
var
  mtc: TMTCoordinator;
begin
  mtc:= TMTCoordinator.Create;
  mtc.runInMainThread( method, param );
  mtc.Free;
end;

end.

