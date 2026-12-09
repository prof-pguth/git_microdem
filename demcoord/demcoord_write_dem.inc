{^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^}
{ Part of MICRODEM GIS Program           }
{ PETMAR Trilobite Breeding Ranch        }
{ Released under the MIT Licences        }
{ Copyright (c) 1986-2026 Peter L. Guth  }
{----------------------------------------}
{ include file for demcoord              }
{________________________________________}


{$IfDef ExOddballDEMexports}
{$Else}
   {$I ..\common_code\demcoord_write_odd_dems.inc}
{$EndIf}

{$IfDef ExDTED}
{$Else}
   DEM_save_DTED,
{$EndIf}


function tDEMDataSet.GetDEMCompositeDatumString : shortstring;
begin
   if (DEMheader.DEMUsed = UTMbasedDEM) then begin
      Result := IntToStr(GetEPSGforUTMDatumCode(DEMMapProj));
   end
   else begin
      Result := IntToStr(GetEPSGforGeoDatumCode(DEMMapProj));
   end;
   Result := Result + '+' + IntToStr(DEMheader.VerticalCSTypeGeoKey);
end;


procedure tDEMDataSet.CSVforVDatum(Delta : float64 = -99;fName : PathStr = '');
var
   Lat,Long : float64;
   z : float32;
   Results : tStringList;
begin
   if (Delta < 0) then if AnswerIsYes('1 arc minute instead of 0.2 degrees') then Delta := 1/60 else Delta := 0.02;
   Results := tStringList.Create;
   Results.Add('LONG,LAT,ELEV');
   Lat := trunc(DEMSWcornerLat);
   while Lat <= DEMSWcornerLat + LatSizeMap do begin
      Long := trunc(DEMSWcornerLong - 1);
      while Long <= DEMSWcornerLong + LongSizeMap do begin
         if GetElevFromLatLongDegree(Lat,Long,z) then
            Results.Add(RealToString(Long,-14,-8) + ',' + RealToString(Lat,-14,-8) + ',' + RealToString(z,-8,-2));
         Long := Long + Delta;
      end;
      Lat := Lat + Delta;
   end;
   if (fName = '') then GetFileNameDefaultExt('output for VDatum','.csv',fname);
   Results.SaveToFile(fName);
   Results.Free;
end;


procedure tDEMDataSet.SaveGridSubsetGeotiff(fName : PathStr; DEMGridLimits : tGridLimits);
var
   tName : PathStr;
   NewDEM : integer;
begin
   tName := MDTempDir + 'sub-' + AreaName + '.dem';
   WriteNewFormatDEMwithLimits(DEMGridLimits,tName);
   LoadNewDEM(NewDEM,tName,false);
   DEMGlb[NewDEM].SaveAsGeotiff(fName);
   CloseSingleDEM(NewDEM);
end;


procedure tDEMDataSet.SaveSpecifiedPartOfDEM(var FileName : PathStr; Limits : tGridLimits);
begin
   WriteNewFormatDEMwithLimits(Limits,FileName);
end;


procedure tDEMDataSet.SavePartOfDEMWithDataGeotiff(var FileName : PathStr);
var
   tName : PathStr;
   NewDEM : integer;
begin
   tName := MDTempDir + 'temp_' + AreaName + '.dem';
   {$If Defined(SavePartDEM)} WriteLineToDebugFile('SavePartOfDEMWithDataGeotiff in,  DEM=' + IntToStr(ThisDEM) + ' ' + AreaName + ' ' + KeyParams); {$EndIf}
   SavePartOfDEMWithData(tName);
   NewDEM := OpenNewDEM(tName,false);
   {$If Defined(SavePartDEM)} WriteLineToDebugFile('SavePartOfDEMWithDataGeotiff in,  NewDEM=' + IntToStr(ThisDEM) + ' ' + AreaName + ' ' + KeyParams); {$EndIf}
   DEMGlb[NewDEM].SaveAsGeotiff(FileName);
   CloseSingleDEM(NewDEM);
end;

procedure tDEMDataSet.SavePartOfDEMWithData(var FileName : PathStr);
var
   Limits : tGridLimits;
begin
   Limits := FullDEMGridLimits;
   {$If Defined(SavePartDEM)} WriteLineToDebugFile('DEM=' + IntToStr(ThisDEM) + ' ' + AreaName + ' tDEMDataSet.SavePartOfDEMWithData full ' + GridLimitsToString(Limits)); {$EndIf}
   FilledGridBox(Limits);
   {$If Defined(SavePartDEM)} WriteLineToDebugFile('DEM=' + IntToStr(ThisDEM) + ' ' + AreaName + ' with data ' + GridLimitsToString(Limits)); {$EndIf}
   WriteNewFormatDEMwithLimits(Limits,FileName);
end;


procedure tDEMDataSet.AskAndWriteNewFormatDEM(var FileName : PathStr; WhatFor : shortstring = '');
begin
   {$IfDef VCL}
      if (FileName = '') or (not FileExtEquals(FileName,'.DEM')) then begin
         if (FileName = '') or (not ValidPath(FileName)) then begin
            FileName := AreaName;
            StripInvalidPathNameChars(Filename);
            FileName := DEMDefs.WriteDEMDir + FileName;
         end;
         if (WhatFor <> '') then WhatFor := ' for ' + WhatFor;
         if not GetFileNameDefaultExt('New DEM' + WhatFor,'DEM|*.dem',FileName) then exit;
         DEMDefs.WriteDEMDir := ExtractFilePath(FileName);
      end;
   {$EndIf}

   DEMFileName := FileName;
   WriteNewFormatDEMwithLimits(FullDEMGridLimits,FileName);
end;

procedure tDEMDataSet.WriteNewFormatDEM(FileName : PathStr);
begin
   DEMFileName := FileName;
   WriteNewFormatDEMwithLimits(FullDEMGridLimits,FileName);
end;


procedure tDEMDataSet.WriteNewFormatDEMwithLimits(Limits : tGridLimits; FileName : PathStr);

      function HeaderToString(NewHeadRecs : tDEMheader) : ANSIstring;
      var
         i : integer;
      begin
         Result := '*MICRODEMv5' + #13 +
                   'numcol=' + IntToStr(NewHeadRecs.NumCol) + #13 +
                   'numrow=' + IntToStr(NewHeadRecs.NumRow) + #13 +
                   'maxz=' + RealToString(NewHeadRecs.StoredMaxElev,-18,-6) + #13 +
                   'minz=' + RealToString(NewHeadRecs.StoredMinElev,-18,-6) + #13 +
                   'dx=' + RealToString(NewHeadRecs.DEMxSpacing,-18,-10) + #13 +
                   'dy=' + RealToString(NewHeadRecs.DEMySpacing,-18,-10) + #13 +
                   'llx=' + RealToString(NewHeadRecs.SWCornerX,-18,-8) + #13 +
                   'lly=' + RealToString(NewHeadRecs.SWCornerY,-18,-8) + #13 +
                   'utmzone=' + IntToStr(NewHeadRecs.UTMZone) + #13 +
                   'newproj=' + IntToStr(NewHeadRecs.DEMUsed) + #13 +
                   'precision=' + IntToStr(NewHeadRecs.DEMPrecision) + #13 +
                   'spaceunit=' +IntToStr(Ord(tSpacingUnit(NewHeadRecs.DataSpacing))) + #13 +
                   'elevunit=' + IntToStr(Ord(tElevUnit(NewHeadRecs.ElevUnits))) + #13 +
                   'hemi=' + NewHeadRecs.LatHemi + #13 +
                   'h_datum=' + NewHeadRecs.h_DatumCode + #13 +
                   'VertCSType=' + IntToStr(NewHeadRecs.VerticalCSTypeGeoKey) + #13 +
                   'pixel_is=' + IntToStr(NewHeadRecs.RasterPixelIsGeoKey1025) + #13 +
                   'missing=' + IntToStr(NewHeadRecs.MissingValue) + #13 +
                   'wkt=' + NewHeadRecs.wktString + #13;
          if (DEMMapProj.GeoKeys.Code3075 <> 0) then begin
             Result := Result + '3075=' + IntToStr(DEMMapProj.GeoKeys.Code3075) + #13;
             for I := 1 to DEMMapProj.GeoKeys.NumKeys do
                Result := Result + IntToStr(DEMMapProj.GeoKeys.KeyCode[i]) + '=' + RealToString(DEMMapProj.GeoKeys.KeyVal[i],-18,-8) + #13;
          end;
          Result := Result + '*END' + #13;
      end;

    procedure CheckVAT;
    begin
       if FileExists(VATFileName) then begin
         FileName := ChangeFileExt(FileName,'.vat.dbf');
         CopyFile(VATFileName,FileName);
       end;
    end;


var
   fFile : file;
   x    : integer;
   MinZ,MaxZ : float32;
   Dir      : DirStr;
   Name     : NameStr;
   Ext      : ExtStr;
   HeaderString : ANSIstring;
   HeaderBytes : array[0..2048] of byte;
   NewHeadRecs : tDEMheader;
   avgelev : float32;
begin {procedure tDEMDataSet.WriteNewFormatDEMwithLimits}
   {$If Defined(RecordWriteDEM) or Defined(RecordZRange)} HighlightLineToDebugFile('WriteNewFormatDEM Elev range: ' + ZRange); {$EndIf}
   {$If Defined(SavePartDEM)} WriteLineToDebugFile(AreaName + ' tDEMDataSet.WriteNewFormatDEM, full ' + GridLimitsToString(FullDEMGridLimits) + '  writing ' + GridLimitsToString(Limits)); {$EndIf}

   if (FileName = '') then begin
       if not GetFileNameDefaultExt('Save DEM in MICRODEM format','*.dem',FileName) then exit;
   end;

    if (FileExtEquals(FileName,'.TIF')) then begin
       SaveAsGeotiff(FileName);
       CheckVAT;
       exit;
    end;

   try
      ShowHourglassCursor;
      if (SelectionMap <> Nil) then SelectionMap.ClosingMapNotAllowed := true;
      FSplit(FileName,Dir,Name,Ext);
      SafeMakeDir(Dir);

      {$IfDef RecordWriteDEM} WriteLineToDebugFile('Start DEM write ' + FileName); {$EndIf}

      NewHeadRecs := DEMheader;
      if (Limits.XGridHigh <> FullDEMGridLimits.XGridHigh) or (Limits.YGridHigh <> FullDEMGridLimits.YGridHigh) or
         (Limits.XGridLow <> FullDEMGridLimits.XGridLow) or (Limits.YGridLow <> FullDEMGridLimits.YGridLow) then begin
            NewHeadRecs.NumCol := succ(Limits.XGridHigh - Limits.XGridLow);
            NewHeadRecs.NumRow := succ(Limits.YGridHigh - Limits.YGridLow);
            if (DEMheader.NumCol <> NewHeadRecs.NumCol) or (DEMheader.NumRow <> NewHeadRecs.NumRow) then begin
               NewHeadRecs.SWCornerX := DEMHeader.SWCornerX + Limits.XGridLow * DEMheader.DEMxSpacing;
               NewHeadRecs.SWCornerY := DEMHeader.SWCornerY + Limits.YGridLow * DEMheader.DEMySpacing;
            end;

            BoxAreaExtremeElevations(Limits,MinZ,MaxZ,avgelev);
            NewHeadRecs.MinElev := MinZ;
            NewHeadRecs.MaxElev := MaxZ;
            NewHeadRecs.StoredMinElev := MinZ / ElevationMultiple;
            NewHeadRecs.StoredMaxElev := MaxZ / ElevationMultiple;
      end;

      {$IfDef RecordWriteDEM} WriteLineToDebugFile('Done limits DEM write ' + FileName); {$EndIf}

       CleanUpFileName(FileName);
       assignFile(fFile,FileName);
       rewrite(fFile,1);
       FillChar(HeaderBytes,2049,0);
       HeaderString := HeaderToString(NewHeadRecs);
       {$IfDef RecordWriteDEM} WriteLineToDebugFile('Length header string=' + IntToStr(Length(HeaderString)) + '  ' + HeaderString); {$EndIf}
       StringToByteArray(HeaderString,HeaderBytes);
       {$IfDef RecordWriteDEM} WriteLineToDebugFile('StringToByteArray OK'); {$EndIf}
       BlockWrite(fFile,HeaderBytes[1],2048);
       {$IfDef RecordWriteDEM} WriteLineToDebugFile('Ready for actual DEM write ' + FileName); {$EndIf}

       ShowHourglassCursor;
       for x := Limits.XGridLow to Limits.XGridHigh do begin
          //if (x mod 50 = 0) and ShowDEMReadingProgress and (NewHeadRecs.NumCol > 4000) then UpDateProgressBar(x/pred(NewHeadRecs.NumCol));
          if (NewHeadRecs.DEMPrecision = FloatingPointDEM) then begin
             BlockWrite(Ffile,ShortFloatElevations^[x]^[Limits.YGridLow],4*NewHeadRecs.NumRow);
          end
          else if (NewHeadRecs.DEMPrecision = ByteDEM) then begin
             BlockWrite(Ffile,ByteElevations^[x]^[Limits.YGridLow],NewHeadRecs.NumRow);
          end
          else if (NewHeadRecs.DEMPrecision = WordDEM) then begin
             BlockWrite(Ffile,WordElevations^[x]^[Limits.YGridLow],2*NewHeadRecs.NumRow);
          end
          else if (NewHeadRecs.DEMPrecision = LongWordDEM) then begin
             BlockWrite(Ffile,LongWordElevations^[x]^[Limits.YGridLow],4*NewHeadRecs.NumRow);
          end
          else begin
             BlockWrite(Ffile,SmallIntElevations[x]^[Limits.YGridLow],2*NewHeadRecs.NumRow);
             {$IfDef RecordFullWriteDEM} writeLineToDebugFile('Last in column: ' + IntToStr(DTEDCols[x]^[pred(HeadRecs.NumRow)])); {$EndIf}
          end;
       end;
       CloseFile(FFile);
       CheckVAT;
    finally
       DEMstatus := dsSaved;
       ShowDefaultCursor;
       if (SelectionMap <> Nil) then SelectionMap.ClosingMapNotAllowed := false;
    end;
   {$IfDef RecordWriteDEM} WriteLineToDebugFile('End DEM write'); {$EndIf}
end {procedure tDEMDataSet.WriteNewFormatDEMwithLimits};


   //{$Define ExcludeWriteSminSmax}
   //{$Define ExcludeWriteMissing}

   procedure StreamLongInt(var TIFFFile : TBufferedFileStream; Value : LongInt);  inline;
   begin
      TiffFile.Write(Value,4);
   end;

   procedure StreamWord(var TIFFFile : TBufferedFileStream; Value : Word); inline;
   begin
      TiffFile.Write(Value,2);
   end;

   procedure StreamFieldEntry(var TIFFFile : TBufferedFileStream; Tag,TypeField : word; Length,Offset : LongInt); inline;
   begin
      StreamWord(TIFFFile,Tag);
      StreamWord(TIFFFile,TypeField);
      StreamLongInt(TIFFFile,Length);
      StreamLongInt(TIFFFile,Offset);
      //{$IfDef GeotiffSave} WriteLineToDebugFile('tag=' + IntegerToString(Tag,5) + '  type=' + TiffTypeName(TypeField) + '  Length=' + IntegerToString(Length,4) + '  Value=' + IntToStr(Offset)); {$EndIf}
   end;

   procedure StreamWordFieldEntry(var TIFFFile : TBufferedFileStream; Tag,TypeField,Length,Offset : word); inline;
   begin
      StreamWord(TIFFFile,Tag);
      StreamWord(TIFFFile,TypeField);
      StreamWord(TiffFile,Length);
      StreamWord(TIFFFile,Offset);
      //{$IfDef GeotiffSave} WriteLineToDebugFile('tag=' + IntegerToString(Tag,5) + '  type=' + TiffTypeName(TypeField) + '  Length=' + IntegerToString(Length,4) + '  Value=' + IntToStr(Offset)); {$EndIf}
   end;

   procedure StreamFieldEntryIncrementOffset(var TIFFFile : TBufferedFileStream; Tag,TypeField : word; Length : longint; var Offset : LongInt); inline;
   begin
      StreamWord(TIFFFile,Tag);
      StreamWord(TIFFFile,TypeField);
      StreamLongInt(TIFFFile,Length);
      StreamLongInt(TIFFFile,Offset);
      //{$IfDef GeotiffSave} WriteLineToDebugFile('tag=' +  IntegerToString(Tag,5) + ' type=' + TiffTypeName(TypeField) + ' Length=' + IntegerToString(Length,4) + ' Offset=' + IntToStr(Offset) + '  Bytes=' + IntToStr(Length * GeotiffTypeSize(TypeField)));     {$EndIf}
      Offset := Offset + Length * GeotiffTypeSize(TypeField);
   end;


procedure tDEMDataSet.SaveAsGeotiff(SaveName : PathStr = '');
var
   AffineMatrix : tAffineMatrix;
begin
   SaveAsGeotiffWithAffine(AffineMatrix,false,SaveName);
end;


procedure tDEMDataSet.SaveAsGeotiffWithAffine(AffineMatrix : tAffineMatrix;  AddAffine : boolean; SaveName : PathStr = '');
//procedure tDEMDataSet.SaveAsGeotiff(SaveName : PathStr = ''; AddAffine : false; AffineMatrix : tAffineMatrix);
var
   WField : word;
   ASCIIsize : int32;
   Offset,NumEnt, SF,MissingSize,WidthImage,HeightImage,BytesPer,RowBytes,GeokeyEntries : int32;
   TIFFHeader : tTiffHeader;
   b  : array[1..4] of byte;
   TIFFFile : TBufferedFileStream;
   MissingStr,AsciiStr : ShortString;

//{$Define TrackMissing}
//{$Define GeotiffSaveFull}

         procedure WriteTheDEM;
         //writing from the top left down, using default and not setting tag 274
         var
            LongRun  : ^tByteRow;
            zees     : ^tIntRow;
            FloatRow : ^tFloatRow;
            x,y : integer;
            z : float32;
            {$IfDef TrackMissing} nMiss,nGood : int64; {$EndIf}
         begin
            {$IfDef TrackMissing} nMiss := 0;  nGood := 0; {$EndIf}
            if ShowDEMReadingProgress then StartProgress('Save ' + ExtractFileName(SaveName));
            if (TiffHeader.BitsPerSample = 8) then New(LongRun)
            else if (TiffHeader.BitsPerSample = 16) then new(zees)
            else New(FloatRow);
            for y := pred(DEMheader.NumRow) downto 0 do begin
               if (TiffHeader.BitsPerSample = 32) then begin
                  for x := 0 to pred(DEMheader.NumCol) do begin
                     if GetElevMetersOnGrid(x,y,z) then begin
                        FloatRow^[x] := z;
                        {$IfDef TrackMissing} Inc(nGood); {$EndIf}
                     end
                     else begin
                        FloatRow^[x] := DEMheader.MissingValue;
                        {$IfDef TrackMissing} inc(nMiss); {$EndIf}
                     end;
                  end;
                  TiffFile.Write(FloatRow^[0],RowBytes);
               end
               else if (TiffHeader.BitsPerSample = 16) then begin
                  for x := 0 to pred(DEMheader.NumCol) do begin
                     if GetElevMetersOnGrid(x,y,z) then zees^[x] := round(z)
                     else zees^[x] := DEMheader.MissingValue;
                  end;
                 TiffFile.Write(zees^[0],RowBytes);
               end
               else if (TiffHeader.BitsPerSample = 8) then begin
                  for x := 0 to pred(DEMheader.NumCol) do begin
                     if GetElevMetersOnGrid(x,y,z) then LongRun^[x] := ValidByteRange(round(z))
                     else LongRun^[x] := 255;
                  end;
                  TiffFile.Write(LongRun^[0],RowBytes);
               end;
               if (y mod 50 = 0) and ShowSatProgress then UpdateProgressBar((pred(DEMheader.NumRow)-y)/pred(DEMheader.NumRow));
            end {for y};
            if (TiffHeader.BitsPerSample = 8) then Dispose(LongRun)
            else if (TiffHeader.BitsPerSample = 16) then Dispose(zees)
            else Dispose(FloatRow);
            {$IfDef TrackMissing}  WriteLineToDebugFile('Written to geotiff, good pts=' + IntToStr(nGood) + ' missing pts=' + IntToStr(nMiss)); {$EndIf}
            if ShowDEMReadingProgress then EndProgress;
         end;


         procedure BlockWriteDouble(z : Double);
         begin
            TiffFile.Write(z,SizeOf(Double));
         end;

begin {procedure tDEMDataSet.SaveAsGeotiffWithAffine}
   if (SaveName = '') then begin
      if (DEMFileName <> '') then SaveName := ChangeFileExt(DEMFileName,'.tif')
      else SaveName := areaName + '.tif';
      if not GetFileNameDefaultExt('GEOTIFF name','GEOTIFF|*.tif',SaveName) then exit;
   end;
   {$If Defined(GeotiffSave) or Defined(TrackMissing)}
      WriteLineToDebugFile('tDEMDataSet.SaveAsGeotiff in, grid=' + IntToStr(ThisDEM) + '  ' + SaveName + '  ' + KeyParams + ' missing value=' + IntToStr(DEMheader.MissingValue));
   {$EndIf}
   ShowHourglassCursor;

   case DEMheader.DEMPrecision of
      ByteDEM             : TiffHeader.BitsPerSample := 8;
      WordDEM,SmallIntDEM : TiffHeader.BitsPerSample := 16;
      LongWordDEM,
      FloatingPointDEM    : TiffHeader.BitsPerSample := 32;
   end;

   case DEMheader.DEMPrecision of
      WordDEM,ByteDEM   : SF := 1;
      SmallIntDEM       : SF := 2;
      FloatingPointDEM  : SF := 3;
   end;

    NumEnt := 18;
(*
   {$IfDef ExludeWriteSminSmax}
      NumEnt := NumEnt - 2;
   {$EndIf}
   {$IfDef ExcludeWriteMissing}
      NumEnt := NumEnt - 1;
   {$EndIf}
*)
   {$IfDef GeotiffSaveFull} WriteLineToDebugFile('tDEMDataSet.SaveAsGeotiff setup done'); {$EndIf}

   GeoKeyEntries := 6;
   WidthImage := DEMheader.NumCol;
   HeightImage := DEMheader.NumRow;
   BytesPer := TiffHeader.BitsPerSample div 8;
   RowBytes := BytesPer * WidthImage;
   {$IfDef GeotiffSaveFull} WriteLineToDebugFile('width=' + IntToStr(WidthImage) + ' height=' + IntToStr(HeightImage) + '  bp='  + IntToStr(BytesPer) + '  RowBytes='  + IntToStr(RowBytes)); {$EndIf}
   TiffHeader.StripByteCounts := WidthImage * HeightImage * BytesPer;
   {$IfDef GeotiffSaveFull} WriteLineToDebugFile('tDEMDataSet.SaveAsGeotiff did strip byte counts'); {$EndIf}

   if (DEMheader.DEMUsed = UTMbasedDEM) then AsciiStr := ' UTM|'
   else AsciiStr := ' Geographic (Lat/Lon)|Units = dd|OK';
   AsciiStr := MapFromMICRODEMstr + AsciiStr + '|mdz=' + IntToStr(ord(DEMheader.ElevUnits)) + '/' + ElevUnitsAre(DEMheader.ElevUnits) + #0;
   ASCIIsize := length(AsciiStr);

   MissingStr := RealToString(DEMheader.MissingValue,-12,-2) + #0;
   MissingSize := Length(MissingStr);

   if (DEMheader.DEMUsed = UTMbasedDEM) or ((DEMMapProj <> Nil) and (DEMMapProj.PName = UK_OS)) then wfield := 1
   else wField := 2;
   TiffHeader.StripOffsets := NumEnt*12 + 8 {TIFF version plus first offset} + 2 {NumFields} + 4 {0 ending offset};
   TiffFile := TBufferedFileStream.Create(SaveName, fmCreate);

   {Byte Order}          B[1] := 73;   B[2] := 73;  TiffFile.Write(B,2);
   {TIFF version number} B[1] := 42;   B[2] := 0;   TiffFile.Write(B,2);
   StreamLongInt(TiffFile,8); {Offset to first Image File Directory}
   StreamWord(TiffFile,NumEnt);

   StreamFieldEntry(TIFFFile,256,3,1,WidthImage);            //1
   StreamFieldEntry(TIFFFile,257,3,1,HeightImage);           //2
   StreamFieldEntry(TIFFFile,258,3,1,TiffHeader.BitsPerSample);   //3
   StreamFieldEntry(TIFFFile,259,3,1,1);                     //4  Compression
   StreamFieldEntry(TIFFFile,262,3,1,1);                     //5   PhotometricInterpretation
   StreamFieldEntry(TIFFFile,273,3,1,TiffHeader.StripOffsets);   //6

   Offset := TiffHeader.StripOffsets + TiffHeader.StripByteCounts;

   StreamFieldEntry(TIFFFile,277,3,1,1);                            //7   SamplesPerPixel
   StreamFieldEntry(TIFFFile,278,4,1,HeightImage);                  //8   {RowsPerStrip}
   StreamFieldEntry(TIFFFile,279,4,1,TiffHeader.StripByteCounts);   //9
   StreamFieldEntry(TIFFFile,284,3,1,1);                            //10  {PlanarConfiguration}
   StreamFieldEntry(TIFFFile,339,3,1,SF);                           //11

   {$IfDef GeotiffSaveFull} WriteLineToDebugFile('tDEMDataSet.SaveAsGeotiff before smax/smin'); {$EndIf}

   //{$IfDef ExcludeWriteSminSmax}
   //{$Else}
      StreamFieldEntryIncrementOffset(TIFFFile,340,12,1,Offset);        //12
      StreamFieldEntryIncrementOffset(TIFFFile,341,12,1,Offset);        //13
   //{$EndIf}

   {start Geotiff entries}
   StreamFieldEntryIncrementOffset(TIFFFile,33550,12,3,Offset);     //14     scale x,y,z
   StreamFieldEntryIncrementOffset(TIFFFile,33922,12,6,Offset);     //15    ModelTiePointOffset
   StreamFieldEntryIncrementOffset(TIFFFile,34735,3,4*GeoKeyEntries,Offset);  //16    Geotiff GeoKeyDirectoryOffset
   StreamFieldEntryIncrementOffset(TIFFFile,34737,2,ASCIIsize,Offset);  //17

   //{$IfDef ExcludeWriteMissing}
   //{$Else}
      StreamFieldEntryIncrementOffset(TIFFFile,42113,2,MissingSize,Offset);       //18   Missing Data
   //{$EndIf}
   {end Geotiff}

   StreamLongInt(TIFFFile,0); //0 offset marking end

   {$IfDef GeotiffSaveFilePos} WriteLineToDebugFile('starting DEM write, filepos=' + IntToStr(FilePos(TiffFile))); {$EndIf}
   WriteTheDEM;
   {$IfDef GeotiffSaveFilePos} WriteLineToDebugFile('done DEM write, filepos=' + IntToStr(FilePos(TiffFile))); {$EndIf}

   {$IfDef ExcludeWriteSminSmax}
   {$Else}
      BlockWriteDouble(DEMheader.MinElev);  //340
      BlockWriteDouble(DEMheader.MaxElev);  //341
   {$EndIf}

   {$IfDef GeotiffSaveFilePos} WriteLineToDebugFile('start 33550, filepos=' + IntToStr(FilePos(TiffFile))); {$EndIf}
   BlockWriteDouble(DEMheader.DEMxSpacing);
   BlockWriteDouble(DEMheader.DEMySpacing);
   BlockWriteDouble(0);

   {$IfDef GeotiffSaveFilePos} WriteLineToDebugFile('start 33922, filepos=' + IntToStr(FilePos(TiffFile))); {$EndIf}
   {$IfDef GeotiffCorner} WriteLineToDebugFile('Write DEM,  NW cornerX=' + RealToString(DEMheader.DEMSWCornerX,-18,-6) + '  NW cornerY=' + RealToString(DEMheader.DEMSWCornerY + DEMheader.NumRow * DEMheader.DEMySpacing,-18,-6)); {$EndIf}
   if AddAffine then begin
       BlockWriteDouble(AffineMatrix.XOrigin);
       BlockWriteDouble(AffineMatrix.PixelWidth);
       BlockWriteDouble(AffineMatrix.RowRotation);
       BlockWriteDouble(AffineMatrix.YOrigin);
       BlockWriteDouble(AffineMatrix.ColRotation);
       BlockWriteDouble(AffineMatrix.PixelHeight);
   end
   else begin
       BlockWriteDouble(0);
       BlockWriteDouble(0);
       BlockWriteDouble(0);
       BlockWriteDouble(GeotiffNWCornerX);
       BlockWriteDouble(GeotiffNWCornerY);
       BlockWriteDouble(0);
   end;

   {$IfDef GeotiffSaveFilePos} WriteLineToDebugFile('start 34735 Geotiff keys, filepos=' + IntToStr(FilePos(TiffFile))); {$EndIf}
   StreamWordFieldEntry(TIFFFile,1,1,0,pred(GeoKeyEntries));
   StreamWordFieldEntry(TIFFFile,1024,0,1,wField);  {1 is for projection coords, 2 for Lat/long}
   StreamWordFieldEntry(TIFFFile,1025,0,1,DEMheader.RasterPixelIsGeoKey1025); {1=RasterPixelIsArea, 2=RasterPixelIsPoint}
   StreamWordFieldEntry(TIFFFile,1026,34737,12,0);

   if (DEMMapProj <> Nil) and (DEMMapProj.PName = UK_OS) then begin
      StreamWordFieldEntry(TIFFFile,3072,0,1,27700);
   end
   else if (DEMheader.DEMUsed = UTMbasedDEM) then begin
      StreamWordFieldEntry(TIFFFile,3072,0,1,GetEPSGforUTMDatumCode(DEMMapProj));
   end
   else begin
      StreamWordFieldEntry(TIFFFile,2048,0,1,GetEPSGforGeoDatumCode(DEMMapProj));
   end;

   StreamWordFieldEntry(TIFFFile,4096,0,1,DEMheader.VerticalCSTypeGeoKey);

   TiffFile.Write(AsciiStr[1],ASCIIsize);

   {$IfDef ExcludeWriteMissing}
   {$Else}
      TiffFile.Write(MissingStr[1],MissingSize);
   {$EndIf}

   {$IfDef GeotiffSaveFilePos} WriteLineToDebugFile('all done, filepos=' + IntToStr(FilePos(TiffFile))); {$EndIf}
   TiffFile.Free;
   DEMstatus := dsSaved;
   ShowDefaultCursor;
   {$IfDef GeotiffSave} WriteLineToDebugFile('tDEMDataSet.SaveAsGeotiff out'); {$EndIf}
end {procedure tDEMDataSet.SaveAsGeotiffWithAffine};


function tDEMDataSet.ExportASCII(x1,y1,x2,y2 : integer) : PathStr;
var
   ElevationDecimals,LatLongDecimals,UTMDecimals,
   tf,Col,Row,OutputZFormat : integer;
   z: float32;
   xutm,yutm,Lat,Long,xc,yc,zc : float64;
   ZStr      : shortstring;
   TextOutXYZFile : textfile;
   ASCIIFormat : tASCIIFormat;
   XYZformatform : TXYZformatform;
   Output : tStringList;
   UseStringList : boolean;

   procedure ProcessLine(aLine : shortString);
   begin
      if UseStringList then Output.Add(aline)
      else writeln(TextOutXYZFile,aline);
   end;


begin
   {$IfDef RecordASCIIExport} WriteLineToDebugFile('tDEMDataSet.ExportASCII in'); {$EndIf}
   Result := DEMDefs.WriteDEMDir;

   GetFileNameDefaultExt('extracted XYZ triples','XYZ triples|*.XYZ',Result);
   DEMDefs.WriteDEMDir := ExtractFilePath(Result);
   UseStringList := true;

   XYZformatform := TXYZformatform.Create(Application);
   XYZformatform.RadioGroup1.ItemIndex := MDDef.ASCIIXYFormat;
   XYZformatform.RadioGroup1.ItemIndex := MDDef.ASCIIZUnits;
   if ElevationDEM then begin
      XYZformatform.RadioGroup1.Items[0] := 'Integer default ' + ElevUnitsAre(DEMheader.ElevUnits);
      XYZformatform.ShowModal;
   end;
   MDDef.ASCIIXYFormat := XYZformatform.RadioGroup1.ItemIndex;
   MDDef.ASCIIZUnits := XYZformatform.RadioGroup1.ItemIndex;
   ASCIIFormat := tASCIIFormat(XYZformatform.RadioGroup2.ItemIndex);
   OutputZFormat := XYZformatform.RadioGroup1.ItemIndex;
   CheckEditString(XYZformatform.Edit3.Text,ElevationDecimals);
   CheckEditString(XYZformatform.Edit2.Text,LatLongDecimals);
   CheckEditString(XYZformatform.Edit1.Text,UTMDecimals);
   if (ASCIIFormat = Recenter) then begin
      xc := DEMheader.SWCornerX + 0.5 * DEMheader.NumCol * DEMheader.DEMxSpacing;
      yc := DEMheader.SWCornerY + 0.5 * DEMheader.NumRow * DEMheader.DEMySpacing;
      zc := 0.5 * (DEMheader.MaxElev + DEMheader.MinElev);
   end;

   {$IfDef RecordASCIIExport} WriteLineToDebugFile('ASCII DEM extract to ' + FileName + ' Output z format selected: ' + IntToStr(OutputZFormat) + '  ASCII selected: ' + IntToStr(XYZformatform.RadioGroup2.ItemIndex)); {$EndIf}

   if (ASCIIFormat in [UTMFormat,MGRSFormat,GenerateFormat]) then begin
      if (not CheckForUTMZones) then exit;
      WGS84DatumConstants.DefineDatumFromUTMZone('WGS84',MDDef.DefaultUTMZone,MDDef.DefaultLatHemi,'demcoord 1');
      {$IfDef RecordASCIIExport} WriteLineToDebugFile('UTM zone= ' + IntToStr(MDDef.DefaultUTMZone));   {$EndIf}
   end;

   if UseStringList then begin
      Output := tStringList.Create;
   end
   else begin
      assignFile(TextOutXYZFile,Result);
      rewrite(TextOutXYZFile);
   end;

   if XYZformatform.CheckBox1.Checked then begin
      ZStr := '';
      case ASCIIFormat of
         UTMFormat     : ZStr := 'XUTM,YUTM,ELEVATION';
         LatLongFormat : ZStr := 'LAT,LONG,ELEVATION';
         LongLatFormat : ZStr := 'LONG,LAT,ELEVATION';
      end;
      if (ZStr <> '') then ProcessLine(ZStr);
   end;
   tf := 1;
   CheckEditString(XYZformatform.Edit4.Text,tf);
   XYZformatform.Free;

   {$IfDef RecordASCIIExport} WriteLineToDebugFile('thin factor= ' + IntToStr(tf)); {$EndIf}

   StartProgress('Write ASCII');
   Col := x1;
   while (Col <= x2) do begin
      if (Col mod 100 = 0) then UpdateProgressBar(Col/DEMheader.NumCol);
      Row := y1;
      while (Row <= y2) do begin
         if GetElevMeters(Col,Row,z) then begin
            case OutputZFormat of
               0,
               1 : ZStr := RealToString(z,-7,0);
               2 : ZStr := RealToString(z,-12,ElevationDecimals);
               3 : ZStr := RealToString(10*z,-8,0);
            end;
            DEMGridToLatLongDegree(Col,Row,Lat,Long);
            if ASCIIFormat in [LatLongFormat,LongLatFormat] then begin
               if (ASCIIFormat = LatLongFormat) then ZStr := RealToString(Lat,-15,-LatLongDecimals) + ',' + RealToString(Long,-15,-LatLongDecimals) + ',' + ZStr
               else ZStr := RealToString(Long,-15,-LatLongDecimals) + ',' + RealToString(Lat,-15,LatLongDecimals) + ',' + ZStr;
            end
            else begin
               WGS84DatumConstants.ForwardProjectDegrees(Lat,Long,XUTM,YUTM);
               case ASCIIFormat of
                  UTMFormat  :  ZStr := RealToString(xutm,-15,-UTMDecimals) +  RealToString(yutm,-15,-UTMDecimals) + ',' + ZStr;
                  MGRSFormat :  ZStr:= DEMMapProj.CalculateMGRS(Xutm,Yutm,10) + ',' + ZStr;
                  GenerateFormat : ZStr := '1,'+ RealToString(xutm,-15,-UTMDecimals) + ',' + RealToString(yutm,-15,-UTMDecimals) + ',' + ZStr;
                  Recenter : ZStr := RealToString(xutm - xc,-12,-UTMDecimals) + ',' + RealToString(yutm - yc,-12,-UTMDecimals) + ',' + RealToString(z - zc,-12,ElevationDecimals);
               end {case};
            end;
            ProcessLine(ZStr);
         end;
         inc(Row,tf);
      end {for};
      inc(Col,tf);
   end;
   if UseStringList then begin
      OutPut.SaveToFile(Result);
      OutPut.Destroy;
   end
   else begin
      if (ASCIIFormat = GenerateFormat) then writeln(TextOutXYZFile,'END');
      closeFile(TextOutXYZFile);
   end;
   EndProgress;
end;





