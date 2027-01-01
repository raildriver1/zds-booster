// Standalone stereo output for installations without a usable BASS device.
// An event-driven worker feeds the same train mixer and PA as the BASS stream.
const WaveFrames=MixRate div 50;
var WaveDevice:HWAVEOUT;
    WaveDone,WaveThread:THandle;
    WaveClosing,WaveFailed:Longint;
    WaveHeaders:array[0..3] of TWaveHdr;
    WavePCM:array[0..3,0..2*WaveFrames-1] of SmallInt;

function WaveWorker(param:Pointer):Integer;
var i:Integer;err:MMRESULT;
begin
  Result:=0;i:=0;
  while InterlockedCompareExchange(WaveClosing,0,0)=0 do begin
    if (WaveHeaders[i].dwFlags and WHDR_INQUEUE)<>0 then begin
      if WaitForSingleObject(WaveDone,1000)=WAIT_TIMEOUT then begin
        if not AudioPaused and ((WaveHeaders[i].dwFlags and WHDR_INQUEUE)<>0) then begin
          InterlockedExchange(WaveFailed,1);Exit
        end
      end;
      Continue
    end;
    RA3StreamProc(0,@WavePCM[i,0],SizeOf(WavePCM[i]),nil);
    err:=waveOutWrite(WaveDevice,@WaveHeaders[i],SizeOf(TWaveHdr));
    if err<>0 then begin InterlockedExchange(WaveFailed,1);Exit end;
    i:=(i+1) mod Length(WaveHeaders)
  end
end;

procedure CloseWave;
var i:Integer;
begin
  if WaveThread<>0 then begin
    InterlockedExchange(WaveClosing,1);SetEvent(WaveDone);
    WaitForSingleObject(WaveThread,INFINITE);CloseHandle(WaveThread);WaveThread:=0
  end;
  if WaveDevice<>0 then begin
    waveOutReset(WaveDevice);
    for i:=0 to High(WaveHeaders) do
      if (WaveHeaders[i].dwFlags and WHDR_PREPARED)<>0 then
        waveOutUnprepareHeader(WaveDevice,@WaveHeaders[i],SizeOf(TWaveHdr));
    waveOutClose(WaveDevice);WaveDevice:=0
  end;
  if WaveDone<>0 then begin CloseHandle(WaveDone);WaveDone:=0 end
end;

function OpenWave:Boolean;
var fmt:TWaveFormatEx;i:Integer;tid:Cardinal;err:MMRESULT;
begin
  Result:=False;
  FillChar(fmt,SizeOf(fmt),0);fmt.wFormatTag:=WAVE_FORMAT_PCM;
  fmt.nChannels:=2;fmt.nSamplesPerSec:=MixRate;fmt.wBitsPerSample:=16;
  fmt.nBlockAlign:=4;fmt.nAvgBytesPerSec:=4*MixRate;
  WaveDone:=CreateEvent(nil,False,False,nil);
  if WaveDone=0 then Exit;
  try
    WaveClosing:=0;WaveFailed:=0;
    FillChar(WaveHeaders,SizeOf(WaveHeaders),0);
    err:=waveOutOpen(@WaveDevice,WAVE_MAPPER,@fmt,WaveDone,0,CALLBACK_EVENT);
    if err<>0 then begin NewCabLog('RA3 waveOutOpen error='+IntToStr(err));Exit end;
    for i:=0 to High(WaveHeaders) do begin
      WaveHeaders[i].lpData:=PChar(@WavePCM[i,0]);
      WaveHeaders[i].dwBufferLength:=SizeOf(WavePCM[i]);
      if waveOutPrepareHeader(WaveDevice,@WaveHeaders[i],SizeOf(TWaveHdr))<>0 then Exit
    end;
    WaveThread:=BeginThread(nil,0,@WaveWorker,nil,0,tid);
    Result:=WaveThread<>0
  finally
    if not Result then CloseWave
  end
end;
