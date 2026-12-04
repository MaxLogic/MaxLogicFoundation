unit SkipHelper;

{ Fixture for MaxLogic.Vcl.ImageListConverter tests: routines and cross-unit references. }

interface

uses
  Vcl.Controls, Vcl.ImgList;

procedure UseList(aList: TImageList);
function SharedImageCount: Integer;

implementation

uses
  SharedData;

procedure UseList(aList: TImageList);
begin
  aList.Clear;
end;

function SharedImageCount: Integer;
begin
  Result := SharedData.ImgShared.Count;
end;

end.
