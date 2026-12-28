#ifndef DC_EXTENSIONS
#define DC_EXTENSIONS

#include "common.h"

/* dialog messages */
#define DM_FIRST 0
#define DM_CLOSE DM_FIRST+1 /* A signal that the dialog is about to close */
#define DM_ENABLE DM_FIRST+2
#define DM_GETDLGDATA DM_FIRST+3
#define DM_GETDLGBOUNDS DM_FIRST+4
#define DM_GETITEMBOUNDS DM_FIRST+5
#define DM_GETTEXT DM_FIRST+6 /* Retrieve the text of an edit string or the caption of an item */
#define DM_KEYDOWN DM_FIRST+7
#define DM_KEYUP DM_FIRST+8
#define DM_SETDLGDATA DM_FIRST+9
#define DM_SETFOCUS DM_FIRST+10 /* Set the keyboard focus to the given dialog item */
#define DM_REDRAW DM_FIRST+11 /* Redraw the whole dialog */
#define DM_SETTEXT DM_FIRST+12 /* Set a new string value for an edit line or a new caption for an item */
#define DM_SETMAXTEXTLENGTH DM_FIRST+13 /* Set the maximum length of an edit string */
#define DM_SHOWDIALOG DM_FIRST+14 /* Show/hide the dialog window */
#define DM_SHOWITEM DM_FIRST+15 /* Show/hide a dialog item */
#define DM_GETCHECK DM_FIRST+16 /* Retrieve the state of TCheckBox or TRadioButton items */
#define DM_SETCHECK DM_FIRST+17 /* Change the state of TCheckBox and TRadioButton items */
#define DM_LISTGETITEM DM_FIRST+18 /* Retrieve a list item */
#define DM_LISTGETITEMINDEX DM_FIRST+19 /* Get current item index in a list */
#define DM_LISTSETITEMINDEX DM_FIRST+20 /* Set current item index in a list */
#define DM_LISTDELETE DM_FIRST+21
#define DM_LISTADD DM_FIRST+22
#define DM_LISTADDSTR DM_FIRST+23
#define DM_LISTUPDATE DM_FIRST+24
#define DM_LISTINSERT DM_FIRST+25
#define DM_LISTINDEXOF DM_FIRST+26
#define DM_LISTGETCOUNT DM_FIRST+27
#define DM_LISTGETDATA DM_FIRST+28
#define DM_LISTSETDATA DM_FIRST+29
#define DM_SETDLGBOUNDS DM_FIRST+30
#define DM_SETITEMBOUNDS DM_FIRST+31
#define DM_GETDROPPEDDOWN DM_FIRST+32
#define DM_SETDROPPEDDOWN DM_FIRST+33
#define DM_GETITEMDATA DM_FIRST+34
#define DM_SETITEMDATA DM_FIRST+35
#define DM_LISTSET DM_FIRST+36
#define DM_SETPROGRESSVALUE DM_FIRST+37
#define DM_SETPROGRESSSTYLE DM_FIRST+38
#define DM_SETPASSWORDCHAR DM_FIRST+39
#define DM_LISTCLEAR DM_FIRST+40
#define DM_TIMERSETINTERVAL DM_FIRST+41
#define DM_SETIMAGE DM_FIRST+42 /* Load/clear image in TImage (lParam: PDcImage, or NULL to clear) */
#define DM_ENABLEREDRAW DM_FIRST+43 /* Freeze/unfreeze dialog or list redraw (wParam: 0=disable, 1=enable) */
#define DM_GETFOCUS DM_FIRST+44 /* Retrieve the name (char*) of the currently focused dialog item */
#define DM_GETSELECTION DM_FIRST+45 /* Get text selection in TCustomEdit/TMemo (wParam: int* SelStart, lParam: int* SelLength) */
#define DM_SETSELECTION DM_FIRST+46 /* Set text selection in TCustomEdit/TMemo (wParam: int SelStart, lParam: int SelLength) */
#define DM_REPLACESEL DM_FIRST+47 /* Replace selected text in TCustomEdit/TMemo (lParam: const char* UTF-8) */

/* events messages */
#define DN_FIRST 0x1000
#define DN_CLICK DN_FIRST+1 /* Sent after mouse click */
#define DN_DBLCLICK DN_FIRST+2 /* Sent after mouse double click */
#define DN_CHANGE DN_FIRST+3 /* Sent after the dialog item is changed */
#define DN_GOTFOCUS DN_FIRST+4 /* Sent when the dialog item gets input focus */
#define DN_INITDIALOG DN_FIRST+5 /* Sent before showing the dialog */
#define DN_KILLFOCUS DN_FIRST+6 /* Sent before a dialog item loses the input focus */
#define DN_TIMER DN_FIRST+7 /* Sent when a timer expires */

#define DN_KEYDOWN DM_KEYDOWN
#define DN_KEYUP DM_KEYUP
#define DN_CLOSE DM_CLOSE /* Sent before the dialog is closed */

#define DM_USER 0x4000 /* Starting value for user defined messages */

/* Set/Get Property */
#define TK_STRING  1
#define TK_FLOAT   2
#define TK_INT32   3
#define TK_INT64   4
#define TK_BOOL    5

#define DC_IMAGE_FORMAT_HANDLE 0 /* Data = native handle */
#define DC_IMAGE_FORMAT_FILE   1 /* Data = const char* filename, Size = 0 or icon size */
#define DC_IMAGE_FORMAT_BINARY 2 /* Data = const void* PNG bytes, Size = byte count */
#define DC_IMAGE_FORMAT_RGBA32 3 /* Data = const unsigned char* [R,G,B,A] (0xAABBGGRR LE), Size = DC_IMAGE_SIZE(w, h) */
#define DC_IMAGE_FORMAT_BGRA32 4 /* Data = const unsigned char* [B,G,R,A] (0xAARRGGBB LE), Size = DC_IMAGE_SIZE(w, h) */

#define DC_IMAGE_SIZE(w, h) (((uintptr_t)(w) & 0xFFFF) | (((uintptr_t)(h) & 0xFFFF) << 16))

#define DC_MAKE_BGRA(r, g, b, a) ( \
    ((uint32_t)(uint8_t)(b))       | \
    ((uint32_t)(uint8_t)(g) << 8)  | \
    ((uint32_t)(uint8_t)(r) << 16) | \
    ((uint32_t)(uint8_t)(a) << 24) )

#define DC_MAKE_RGBA(r, g, b, a) ( \
    ((uint32_t)(uint8_t)(r))       | \
    ((uint32_t)(uint8_t)(g) << 8)  | \
    ((uint32_t)(uint8_t)(b) << 16) | \
    ((uint32_t)(uint8_t)(a) << 24) )

#define DC_MAKE_BGR(r, g, b) DC_MAKE_BGRA((r), (g), (b), 0xFF)
#define DC_MAKE_RGB(r, g, b) DC_MAKE_RGBA((r), (g), (b), 0xFF)

typedef void (DCPCALL *tDCImageFreeProc)(void* Data);

typedef struct {
    void*     Data;     /* HICON/HBITMAP, file/theme string, or raw pixel/image buffer */
    uintptr_t Size;     /* Byte count (BINARY), icon size (FILE), or DC_IMAGE_SIZE(w, h) (RGBA32/BGRA32) */
    uintptr_t Format;   /* DC_IMAGE_FORMAT_* */
    tDCImageFreeProc Free;     /* Optional cleanup callback invoked after DC reads Data */
} TDCImage, *PDCImage;

/* Log messages */
#define DC_LOG_MSG_INFO     0
#define DC_LOG_MSG_SUCCESS  1
#define DC_LOG_MSG_ERROR    2
#define DC_LOG_MSG_WARNING  3

/* ExecuteCommand FuncResult */
#define DC_CFR_SUCCESS   0
#define DC_CFR_DISABLED  1
#define DC_CFR_NOT_FOUND 2

/* Initialization output flags (reported by plugin into StartupInfo->OutFlags) */
#define EXT_CAPS_WLX_LCLHANDLE (1u << 0)  /* Pass LCL TWinControl handle in ParentWin */
//  ...
#define EXT_INIT_FAILED       (1u << 31)  /* ExtensionInitialize failed (OutErrorMsg set) */


// MessageBox: To indicate the buttons displayed in the message box,
// specify one of the following values.
#define MB_OK               0x00000000
#define MB_OKCANCEL         0x00000001
#define MB_ABORTRETRYIGNORE 0x00000002
#define MB_YESNOCANCEL      0x00000003
#define MB_YESNO            0x00000004
#define MB_RETRYCANCEL      0x00000005
#define MB_ICONHAND         0x00000010
#define MB_ICONQUESTION     0x00000020
#define MB_ICONEXCLAMATION  0x00000030
#define MB_ICONASTERICK     0x00000040
#define MB_ICONWARNING      MB_ICONEXCLAMATION
#define MB_ICONERROR        MB_ICONHAND
#define MB_ICONSTOP         MB_ICONHAND
#define MB_ICONINFORMATION  MB_ICONASTERICK
// MessageBox: To indicate the default button, specify one of the following values.
#define MB_DEFBUTTON1       0x00000000
#define MB_DEFBUTTON2       0x00000100
#define MB_DEFBUTTON3       0x00000200
#define MB_DEFBUTTON4       0x00000300
// MessageBox: Return values
#define ID_OK     1
#define ID_CANCEL 2
#define ID_ABORT  3
#define ID_RETRY  4
#define ID_IGNORE 5
#define ID_YES    6
#define ID_NO     7
#define ID_CLOSE  8
#define ID_HELP   9
// DialogBoxParam: Flags
#define DB_LFM      0    // Data contains a form in the LFM format
#define DB_LRS      1    // Data contains a form in the LRS format
#define DB_FILENAME 2    // Data contains a form file name (*.lfm)
#define DB_ASYNC    4

/* other */
#define EXT_MAX_PATH  16384 /* 16 Kb */

/* Dialog window callback function */
typedef intptr_t (DCPCALL *tDlgProc)(uintptr_t pDlg, char* DlgItemName, intptr_t Msg, intptr_t wParam, intptr_t lParam);
/* Definition of callback functions called by the DLL */
typedef BOOL (DCPCALL *tInputBoxProc)(char* Caption, char* Prompt, BOOL MaskInput, char* Value, int ValueMaxLen);
typedef int (DCPCALL *tMessageBoxProc)(char* Text, char* Caption, long Flags);
typedef int (DCPCALL *tMsgChoiceBoxProc)(char* Text, char* Caption, char** Buttons, int BtnDef, int BtnEsc);
typedef BOOL (DCPCALL *tDialogBoxLFMProc)(intptr_t LFMData, unsigned long DataSize, tDlgProc DlgProc);
typedef BOOL (DCPCALL *tDialogBoxLRSProc)(intptr_t LRSData, unsigned long DataSize, tDlgProc DlgProc);
typedef BOOL (DCPCALL *tDialogBoxLFMFileProc)(char* LFMFileName, tDlgProc DlgProc);
typedef uintptr_t (DCPCALL *tDialogBoxParamProc)(void* Data, uint32_t DataSize, tDlgProc DlgProc, uint32_t Flags, void *UserData, void* Reserved);
typedef int (DCPCALL *tTranslateStringProc)(void *Translation, const char *Identifier, const char *Original, char *Output, int OutLen);
typedef intptr_t (DCPCALL *tSetProperty)(uintptr_t pDlg, const char* DlgItemName, const char *PropName, void *PropValue, int PropType);
typedef intptr_t (DCPCALL *tGetProperty)(uintptr_t pDlg, const char* DlgItemName, const char *PropName, void *PropValue, int PropType, int PropSize);
typedef uintptr_t (DCPCALL *tCreateComponent)(uintptr_t pDlg, const char* Parent, const char* DlgItemName, const char* DlgItemClass, void* Reserved);
typedef void (DCPCALL *tLogWriteProc)(const char* Text, int LogMsgType, int Force, int LogFile);
typedef uintptr_t (DCPCALL *tDialogBoxEmbedProc)(uintptr_t Parent, void* Data, uint32_t DataSize, tDlgProc DlgProc, uint32_t Flags, void* UserData);
typedef intptr_t (DCPCALL *tExecuteCommandProc)(uintptr_t Parent, const char* Command, const char* Params);
typedef uintptr_t (DCPCALL *tGetDialogFromHandleProc)(uintptr_t Handle);
typedef intptr_t (DCPCALL *tLuaEvalProc)(const char* Code, const void* Arg, int ArgType, void* ResValue, int ResType, int ResSize);
typedef const char* (DCPCALL *tLuaEvalSimpleProc)(const char* Code, const char* Arg);
 

#pragma pack(push)
#pragma pack(1)
typedef struct {
  uint32_t StructSize;
  char PluginDir[EXT_MAX_PATH];
  char PluginConfDir[EXT_MAX_PATH];
  tInputBoxProc InputBox;
  tMessageBoxProc MessageBox;
  tDialogBoxLFMProc DialogBoxLFM;
  tDialogBoxLRSProc DialogBoxLRS;
  tDialogBoxLFMFileProc DialogBoxLFMFile;
  tDlgProc SendDlgMsg;
  void *Translation;
  tTranslateStringProc TranslateString;
  uintptr_t VersionAPI;
  tMsgChoiceBoxProc MsgChoiceBox;
  tDialogBoxParamProc DialogBoxParam;
  tSetProperty SetProperty;
  tGetProperty GetProperty;
  tCreateComponent CreateComponent;
  char LanguageID[16];
  const char* DCWidgetSet;
  const char* DCVersion;
  const char* DCCommit;
  tLogWriteProc LogWrite;
  tDialogBoxEmbedProc DialogBoxEmbed;
  tExecuteCommandProc ExecuteCommand;
  tGetDialogFromHandleProc GetDialogFromHandle;
  // Reserved for future API extension
  unsigned char Reserved[4076 * sizeof(void *)];
  // Output fields written by plugin
  uintptr_t* OutPluginVersion;
  uint32_t* OutFlags;
  char* OutErrorMsg; // points to a buffer of EXT_MAX_PATH, valid in ExtensionInitialize only
} tExtensionStartupInfo;
#pragma pack(pop)

typedef void (DCPCALL tExtensionInitializeProc)(tExtensionStartupInfo* StartupInfo);
typedef void (DCPCALL tExtensionFinalizeProc)(void* Reserved);

/* Plugin must implement this function for working with Extension API

void DCPCALL ExtensionInitialize(tExtensionStartupInfo* StartupInfo);

void DCPCALL ExtensionFinalize(void* Reserved);

*/

#endif /* DC_EXTENSIONS */
