unit GlyphForm;

interface

uses
  System.Classes, Vcl.Buttons, Vcl.Controls, Vcl.Forms;

type
  TGlyphForm = class(TForm)
    btnOne: TSpeedButton;
    btnTwo: TBitBtn;
    btnStrip2: TSpeedButton;
    btnStrip3: TSpeedButton;
    btn4bit: TBitBtn;
    btnBig: TSpeedButton;
    btnWide: TSpeedButton;
    procedure FormShow(Sender: TObject);
  private
    procedure Check;
  end;

implementation

{$R *.dfm}

procedure TGlyphForm.FormShow(Sender: TObject);
begin
  btnOne.Down := True;
  ActiveControl := btnTwo;
  if Assigned(btnStrip2) and (Sender = btnBig) then
    Check;
end;

procedure TGlyphForm.Check;
begin
  btn4bit.Caption := 'Four';
end;

end.
