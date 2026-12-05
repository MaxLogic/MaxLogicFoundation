unit GlyphUsesForm;

interface

uses
  System.Classes, Vcl.Buttons, Vcl.Controls, Vcl.Forms
  {$IFDEF USE_BASEFORM}
  , Vcl.ExtCtrls
  {$ENDIF}
  ;

type
  TGlyphUsesForm = class(TForm)
    btnUses: TSpeedButton;
  end;

implementation

{$R *.dfm}

end.
