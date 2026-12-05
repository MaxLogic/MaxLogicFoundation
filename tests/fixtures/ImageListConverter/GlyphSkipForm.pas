unit GlyphSkipForm;

interface

uses
  System.Actions, System.Classes, Vcl.ActnList, Vcl.Buttons, Vcl.Controls, Vcl.Forms;

type
  TGlyphSkipForm = class(TForm)
    btnAction: TSpeedButton;
    btnCode: TSpeedButton;
    btnPassed: TBitBtn;
    btnImages: TSpeedButton;
    btnInherited: TSpeedButton;
    btnFine: TSpeedButton;
    btnOther: TJvSpeedButton;
    ActionList1: TActionList;
    actDo: TAction;
    procedure FormCreate(Sender: TObject);
  private
    procedure UseButton(aButton: TControl);
  end;

implementation

{$R *.dfm}

procedure TGlyphSkipForm.FormCreate(Sender: TObject);
begin
  btnCode.Glyph.LoadFromFile('other.bmp');
  UseButton(btnPassed);
  btnFine.Hint := 'fine';
end;

procedure TGlyphSkipForm.UseButton(aButton: TControl);
begin
  aButton.Tag := 1;
end;

end.
