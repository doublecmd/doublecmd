unit uThreadCoordinator;

{$mode ObjFPC}{$H+}

interface

uses
  Classes, SysUtils;

type
  TMTStringParamMethod = procedure (const param: String) of object;
  TMTObjectParamMethod = procedure (const param: TObject) of object;

  { TMTCoordinator }

  TMTCoordinator = class
  private
    _stringMethod: TMTStringParamMethod;
    _stringParam: String;
    _objectMethod: TMTObjectParamMethod;
    _objectParam: TObject;
  private
    procedure callStringParamMethodInMainThread;
    procedure callObjectParamMethodInMainThread;
  public
    procedure runInMainThread( const method: TMTStringParamMethod; const param: String );
    procedure runInMainThread( const method: TMTObjectParamMethod; const param: TObject );
  public
    class procedure ui( const method: TMTStringParamMethod; const param: String ); overload;
    class procedure ui( const method: TMTObjectParamMethod; const param: TObject ); overload;
    class procedure ui( const method: TThreadMethod ); overload;
  end;

implementation

{ TMTCoordinator }

procedure TMTCoordinator.callStringParamMethodInMainThread;
begin
  _stringMethod( _stringParam );
end;

procedure TMTCoordinator.callObjectParamMethodInMainThread;
begin
  _objectMethod( _objectParam );
end;

procedure TMTCoordinator.runInMainThread(
  const method: TMTStringParamMethod;
  const param: String);
begin
  _stringMethod:= method;
  _stringParam:= param;
  TThread.Synchronize( nil, @self.callStringParamMethodInMainThread );
end;

procedure TMTCoordinator.runInMainThread(
  const method: TMTObjectParamMethod;
  const param: TObject);
begin
  _objectMethod:= method;
  _objectParam:= param;
  TThread.Synchronize( nil, @self.callObjectParamMethodInMainThread );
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

class procedure TMTCoordinator.ui(
  const method: TMTObjectParamMethod;
  const param: TObject);
var
  mtc: TMTCoordinator;
begin
  mtc:= TMTCoordinator.Create;
  mtc.runInMainThread( method, param );
  mtc.Free;
end;

end.

