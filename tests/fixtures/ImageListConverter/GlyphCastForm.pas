unit GlyphCastForm;

interface

uses
  System.Classes, Vcl.Buttons, Vcl.Controls, Vcl.Forms;

type
  TGlyphCastForm = class(TForm)
    btnCast: TSpeedButton;
    procedure btnCastClick(Sender: TObject);
  end;

implementation

{$R *.dfm}

procedure TGlyphCastForm.btnCastClick(Sender: TObject);
begin
  TSpeedButton(Sender).Glyph := nil;
end;

end.
