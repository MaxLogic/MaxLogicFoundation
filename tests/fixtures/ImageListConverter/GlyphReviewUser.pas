unit GlyphReviewUser;

interface

uses
  System.Classes, Vcl.Buttons, Vcl.Controls, Vcl.Forms, GlyphReviewForm;

type
  TUnrelatedForm = class(TForm)
    btnShared: TSpeedButton;
  end;

procedure Touch(aForm: TGlyphReviewForm);
procedure TouchOther(aOther: TUnrelatedForm);

implementation

procedure UseControl(aControl: TControl);
begin
  aControl.Tag := 1;
end;

procedure Touch(aForm: TGlyphReviewForm);
begin
  aForm.btnParam.Glyph.LoadFromFile('other.bmp');
  UseControl(aForm.btnQualifiedPass);
  // reads what the button shows, also after a conversion
  THighDpiAdjuster.RenderButtonImage(aForm.btnHandler, nil, 0);
  // the same through MaxLogic.Vcl.ButtonImage, without the runtime adjuster
  RenderButtonImage(aForm.btnShared, nil, 0);
end;

procedure TouchOther(aOther: TUnrelatedForm);
begin
  aOther.btnShared.Glyph := nil;
end;

end.
