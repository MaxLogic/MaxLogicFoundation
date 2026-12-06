unit GlyphActionForm;

interface

uses
  System.Actions, System.Classes, System.ImageList, Vcl.ActnList, Vcl.BaseImageCollection, Vcl.Buttons,
  Vcl.Controls, Vcl.Forms, Vcl.ImageCollection, Vcl.ImgList, Vcl.Menus, Vcl.VirtualImageList;

type
  TGlyphActionForm = class(TForm)
    btnExisting: TSpeedButton;
    btnNew: TBitBtn;
    btnSized16: TBitBtn;
    btnSized24: TBitBtn;
    btnToggleShow: TSpeedButton;
    btnToggleHide: TSpeedButton;
    btnStrip: TBitBtn;
    btnRepeat: TSpeedButton;
    btnGrouped: TSpeedButton;
    btnOther: TBitBtn;
    ActImagesCollection: TImageCollection;
    ActImages: TVirtualImageList;
    ActionList1: TActionList;
    actExisting: TAction;
    actNew: TAction;
    actSized: TAction;
    actToggle: TAction;
    actStrip: TAction;
    actGroup: TAction;
    ActImages2: TVirtualImageList;
    ActionList2: TActionList;
    actOther: TAction;
    PopupMenu1: TPopupMenu;
    mnuNew: TMenuItem;
  end;

implementation

{$R *.dfm}

end.
