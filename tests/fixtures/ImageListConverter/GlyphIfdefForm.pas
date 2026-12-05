unit GlyphIfdefForm;

interface

uses
  System.Classes, Vcl.Buttons, Vcl.Controls, Vcl.Forms;

type
  TGlyphIfdefForm = class;

  {$IFDEF USE_BASEFORM}
  TGlyphIfdefForm = class(TBaseForm)
  {$ELSE}
  TGlyphIfdefForm = class(TForm)
  {$ENDIF}
    btnIfdef: TSpeedButton;
  end;

implementation

{$R *.dfm}

end.
