unit GlyphTwoBodiesForm;

interface

uses
  System.Classes, Vcl.Buttons, Vcl.Controls, Vcl.Forms;

type
  {$IFDEF USE_BASEFORM}
  TGlyphTwoBodiesForm = class(TBaseForm)
    btnTwoBodies: TSpeedButton;
  end;
  {$ELSE}
  TGlyphTwoBodiesForm = class(TForm)
    btnTwoBodies: TSpeedButton;
  end;
  {$ENDIF}

implementation

{$R *.dfm}

end.
