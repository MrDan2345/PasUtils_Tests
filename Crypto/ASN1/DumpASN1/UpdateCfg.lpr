program UpdateCfg;

{$include PasUtilsMode.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes,
  OpenSSL,
  OpenSSLSockets,
  FPHttpClient,
  CommonUtils
;

type TMyHttpClient = class (TFPHTTPClient)
public
  constructor Create(AOwner: TComponent); override;
end;

constructor TMyHttpClient.Create(AOwner: TComponent);
begin
  inherited Create(AOwner);
  MaxChunkSize := 0;
  AllowRedirect := True;
end;

procedure Run;
  const FileName = 'dumpasn1.cfg';
  const URL = 'https://raw.githubusercontent.com/cryptlib/dumpasn1/refs/heads/main/' + FileName;
begin
  WriteLn('Downloading ', FileName);
  TMyHttpClient.SimpleGet(URL, UAppPath / 'dumpasn1.cfg');
  WriteLn('Done.');
end;

begin
  Run;
{$if defined(windows)}
  ReadLn;
{$endif}
end.

