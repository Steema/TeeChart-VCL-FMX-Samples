program Boundary_Tool_Demo;

uses
  Vcl.Forms,
  Boundary_Tool_Main in 'Boundary_Tool_Main.pas' {FormBoundary},
  TeeBoundaryTool in 'C:\Root\TeeChartVCL\sources9\TeeBoundaryTool.pas';

{$R *.res}

begin
  Application.Initialize;
  Application.MainFormOnTaskbar := True;
  Application.CreateForm(TFormBoundary, FormBoundary);
  Application.Run;
end.
