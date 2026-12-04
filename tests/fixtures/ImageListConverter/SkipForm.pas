unit SkipForm;

{ Fixture for MaxLogic.Vcl.ImageListConverter tests: lists that must be skipped, one that converts. }

interface

uses
  System.Classes,
  Vcl.Controls, Vcl.Forms, Vcl.ImgList;

type
  TSkipForm = class(TForm)
    ImgMutated: TImageList;
    ImgPassed: TImageList;
    ImgOk: TImageList;
    ImgStrict: TImageList;
    BalloonHint1: TBalloonHint;
    ImgUnknown: TImageList;
    Unknown1: TControl;
    PngImageList1: TComponent;
  public
    procedure Prepare;
  end;

var
  SkipForm: TSkipForm;

implementation

{$R *.dfm}

uses
  SkipHelper;

procedure TSkipForm.Prepare;
begin
  // ImgMutated.Clear in a comment must not count
  ImgMutated.Clear;
  UseList(ImgPassed);
end;

end.
