unit MaskedForm;

{ Fixture for MaxLogic.Vcl.ImageListConverter tests: legacy masked 24-bit list with 12 images. }

interface

uses
  Winapi.Windows, System.Classes, Vcl.Controls, Vcl.Forms, Vcl.ComCtrls, Vcl.Menus;

type
  TMaskedForm = class(TForm)
    ImageListMasked: TImageList;
    ListView1: TListView;
    MainMenu1: TMainMenu;
  public
    procedure Rebind;
  end;

var
  MaskedForm: TMaskedForm;

implementation

{$R *.dfm}

procedure TMaskedForm.Rebind;
begin
  ListView1.SmallImages := nil;
  ListView1.SmallImages := ImageListMasked;
end;

end.
