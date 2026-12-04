unit SharedData;

{ Fixture for MaxLogic.Vcl.ImageListConverter tests: data module list used from another unit. }

interface

uses
  System.Classes,
  Vcl.Controls, Vcl.ImgList;

type
  TSharedData = class(TDataModule)
    ImgShared: TImageList;
  end;

var
  SharedData: TSharedData;

implementation

{$R *.dfm}

end.
