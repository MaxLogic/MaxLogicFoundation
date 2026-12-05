unit GlyphReviewForm;

interface

uses
  System.Classes, Vcl.Buttons, Vcl.Controls, Vcl.Forms;

type
  TGlyphReviewForm = class(TForm)
    btnCopy: TSpeedButton;
    btnParam: TSpeedButton;
    btnQualifiedPass: TBitBtn;
    btnIndex: TSpeedButton;
    btnDescendant: TSpeedButton;
    btnShared: TSpeedButton;
    btnHandler: TSpeedButton;
    procedure FormCreate(Sender: TObject);
    procedure btnHandlerClick(Sender: TObject);
  end;

implementation

{$R *.dfm}

procedure TGlyphReviewForm.FormCreate(Sender: TObject);
begin
  btnCopy.CopyImage(nil, 0);
  btnHandlerClick(btnHandler);
end;

procedure TGlyphReviewForm.btnHandlerClick(Sender: TObject);
begin
  Tag := 1;
end;

end.
