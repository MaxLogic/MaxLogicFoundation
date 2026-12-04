unit AlphaForm;

// Fixture for MaxLogic.Vcl.ImageListConverter tests: 32-bit list with alpha, UTF-8 with BOM (Größe).

interface

uses
  System.Classes, System.SysUtils,
  Vcl.ComCtrls, Vcl.Controls, Vcl.Forms, Vcl.ImgList, Vcl.StdCtrls, Vcl.ToolWin;

type
  TAlphaForm = class(TForm)
    Label1: TLabel;
    ToolBar1: TToolBar;
    Button1: TButton;
    ImageList32: TImageList;
  private
    procedure ShowFirst;
  end;

var
  AlphaForm: TAlphaForm;

implementation

{$R *.dfm}

procedure TAlphaForm.ShowFirst;
begin
  if ImageList32.Count > 0 then
    Button1.ImageIndex := 0;
end;

end.
