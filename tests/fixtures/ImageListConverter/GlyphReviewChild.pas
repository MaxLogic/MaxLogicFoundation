unit GlyphReviewChild;

interface

uses
  System.Classes, Vcl.Forms, GlyphReviewForm;

type
  TGlyphReviewChild = class(TGlyphReviewForm)
  public
    procedure ResetGlyph;
  end;

implementation

procedure TGlyphReviewChild.ResetGlyph;
begin
  btnDescendant.NumGlyphs := 2;
end;

end.
