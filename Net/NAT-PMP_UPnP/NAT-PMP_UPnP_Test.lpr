program NATPMP_UPnP_Test;

{$include PasUtilsMode.inc}

uses
  {$IFDEF UNIX}
  cthreads,
  {$ENDIF}
  Classes,
  SysUtils,
  CommonUtils,
  NetUtils;

type TNetIntf = record
  var Name: String;
  var Dest: TUInAddr;
  var Gate: TUInAddr;
  var Flags: UInt8;
end;
type TNetIntfArray = array of TNetIntf;

function ReadNetIntf: TNetIntfArray;
  function ConvAddrStr(const AddrStr: String): TUInAddr;
    var Bytes: TUInt8Array;
  begin
    Bytes := UHexToBytes(AddrStr);
    if Length(Bytes) <> 4 then Exit(TUInAddr.Zero);
    Result.Addr32 := PUInt32(@Bytes[0])^;
  end;
  const BufferLen = 2048;
  var fs: TFileStream;
  var Buffer: array[0..BufferLen - 1] of UInt8;
  var Str: String;
  var IntfArr: TUStrArray;
  var IntfStr: TUStrArray;
  var n, i: Int32;
  var NetIntf: TNetIntf;
begin
  Result := nil;
  fs := TFileStream.Create('/proc/net/route', fmOpenRead);
  try
    n := fs.Read(Buffer, SizeOf(Buffer));
    WriteLn(n);
    SetLength(Str, n);
    Move(Buffer, Str[1], n);
    IntfArr := UStrExplode(Str, #$a, True);
    WriteLn(Length(IntfArr));
    for i := 1 to High(IntfArr) do
    begin
      IntfStr := UStrExplode(IntfArr[i], #$9, True);
      if Length(IntfStr) < 4 then Continue;
      if Length(IntfStr[0]) = 0 then Continue;
      NetIntf.Name := IntfStr[0];
      NetIntf.Dest := ConvAddrStr(IntfStr[1]);
      NetIntf.Gate := ConvAddrStr(IntfStr[2]);
      NetIntf.Flags := StrToIntDef(IntfStr[3], 0);
      WriteLn(
        NetIntf.Name, ' ',
        UNetHostAddrToStr(NetIntf.Dest), ' ',
        UNetHostAddrToStr(NetIntf.Gate), ' ',
        IntToStr(NetIntf.Flags)
      );
    end;
  finally
    fs.Free;
  end;
end;

procedure Run;
begin
  ReadNetIntf;
end;

begin
  Run;
{$if defined(windows)}
  ReadLn;
{$endif}
end.

