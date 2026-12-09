{^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^}
{ Part of MICRODEM GIS Program           }
{ PETMAR Trilobite Breeding Ranch        }
{ Released under the MIT Licences        }
{ Copyright (c) 1986-2026 Peter L. Guth  }
{----------------------------------------}
{ include file for nevadia_main.pas with }
{   code for the main DEMIX pipeline     }
{ in general work down options on the    }
{    DEMIX submenu of the main program   }
{ see the MICRODEM help file for full    }
{   details on the options               }
{________________________________________}


const //for the resolution of the DEMs being considered
   FUVnotset = 0;
   FUVoneSec = 1;
   FUV15m = 15;


procedure RemoveNonMatchingfiles(var TheFiles : tStringlist; Mask : ShortString);
var
   i : integer;
   HRDEMname : shortstring;
begin

exit;
//currently doing both DSM and DTM

   for I := pred(TheFiles.Count) downto 0 do begin
      HRDEMname := UpperCase(ExtractFileNameNoExt(TheFiles.Strings[i]));
      if (IdentifyDEMIXtileAsDTMorDSM(HRDEMname) <> Mask)  then begin
         //DeleteMultipleFiles(TileDir, '*.tif');
         //if ValidPath(TileDir) then RmDir(TileDir);
         TheFiles.Delete(i);
      end;
   end;
end;


procedure PermformNAEtest;
//experimental, and obviously very much hardwired
const
   ParamList = 'DEMIX_TILE,AREA,DEM,ELEV_FUV,ELEV_NMAE,ELVD_MAE,STD_ELEV,SLOPE_FUV,SLPD_NMAE,SLPD_MAE,STD_SLOPE,ROUGH_FUV,ROUGH_NMAE,ROUGH_MAE,STD_ROUGH,AVG_SLOPE,BARREN_PC,FOREST_PC';
var
   StatsFName,FUVfName,DiffDistFName,OutName : PathStr;
   i,Recs1,Recs2,StatDB,FUVdb,DDdb : integer;
   Tilename,AreaName,aline,aFilter : shortstring;
   Results : tstringlist;

        procedure InitialFilters;
        begin
           aFilter := 'DEMIX_TILE=' + QuotedStr(TileName) + ' AND CRITERION=' + QuotedStr('ELEV');
           GISdb[FUVdb].ApplyGISFilter(aFilter);
           Recs1 := GISdb[FUVdb].MyData.FiltRecsInDB;

           aFilter := 'DEMIX_TILE=' + QuotedStr(TileName) + ' AND CRITERION=' + QuotedStr('ELVD_MAE');
           GISdb[DDdb].ApplyGISFilter(aFilter);
           Recs2 := GISdb[DDdb].MyData.FiltRecsInDB;
        end;


      procedure DoADEM(aDEM : shortstring);
      var
        FUVelev,MAE,nMAE,StdDev,FUVslope,FUVrough,MAE2,nMAE2,MAE3,nMAE3,StdDev2,StdDev3 : float32;
      begin
         InitialFilters;
         FUVelev := GISdb[FUVdb].MyData.GetFieldByNameAsFloat(aDEM);
         MAE := GISdb[DDdb].MyData.GetFieldByNameAsFloat(aDEM);
         StdDev := GISdb[StatDB].MyData.GetFieldByNameAsFloat('STD_ELEV');
         nMAE := MAE / StdDev;

         aFilter := 'DEMIX_TILE=' + QuotedStr(TileName) + ' AND CRITERION=' + QuotedStr('SLOPE');
         GISdb[FUVdb].ApplyGISFilter(aFilter);
         FUVslope := GISdb[FUVdb].MyData.GetFieldByNameAsFloat(aDEM);
         aFilter := 'DEMIX_TILE=' + QuotedStr(TileName) + ' AND CRITERION=' + QuotedStr('SLPD_MAE');
         GISdb[DDdb].ApplyGISFilter(aFilter);
         MAE2 := GISdb[DDdb].MyData.GetFieldByNameAsFloat(aDEM);
         StdDev2 := GISdb[StatDB].MyData.GetFieldByNameAsFloat('STD_SLOPE');
         nMAE2 := MAE2 / StdDev2;

         if GISdb[StatDB].MyData.FieldExists('STD_ROUGH') then begin
             aFilter := 'DEMIX_TILE=' + QuotedStr(TileName) + ' AND CRITERION=' + QuotedStr('RUFF');
             GISdb[FUVdb].ApplyGISFilter(aFilter);
             FUVrough := GISdb[FUVdb].MyData.GetFieldByNameAsFloat(aDEM);
             aFilter := 'DEMIX_TILE=' + QuotedStr(TileName) + ' AND CRITERION=' + QuotedStr('SLPD_MAE');
             GISdb[DDdb].ApplyGISFilter(aFilter);
             MAE3 := GISdb[DDdb].MyData.GetFieldByNameAsFloat(aDEM);
             StdDev3 := GISdb[StatDB].MyData.GetFieldByNameAsFloat('STD_ROUGH');
             nMAE3 := MAE3 / StdDev3;
         end
         else begin
            nMAE3 := -999;
            MAE3 := -999;
            FUVrough := -999;
            StdDev3 := -999;
         end;

         aLine := TileName + ',' + AreaName + ',' + aDEM + ',' +
             RealToString(FUVelev,-12,-6) + ',' + RealToString(nMAE,-12,-4) + ',' + RealToString(MAE,-12,-2) + ',' + RealToString(StdDev,-12,-4) + ',' +
             RealToString(FUVslope,-12,-6)  + ',' + RealToString(nMAE2,-12,-4)  + ','  + RealToString(MAE2,-12,-2) + ',' + RealToString(StdDev2,-12,-4) + ',' +
             RealToString(FUVrough,-12,-6)  + ',' + RealToString(nMAE3,-12,-4)  + ','  + RealToString(MAE3,-12,-2) + ',' + RealToString(StdDev3,-12,-4) + ',' +
             CommonTileStats(StatDB);
         Results.Add(aLine);
      end;


begin {procedure PermformNAEtest}
  StatsFName := 'H:\demix_db_4.1\demix_db_4.1_tile_stats_DB_05_25_26.dbf';
  FUVfName := 'H:\demix_db_4.1\demix_db_4.1_mixed_fuv_DB_04_14_26.dbf';
  DiffDistFName := 'H:\demix_db_4.1\demix_db_4.1_diff_distrib_DB_04_14_26.dbf';
  OutName := 'H:\demix_db_4.1\demix_db_4.1_nMAE.dbf';

  (*
  StatsFName := 'H:\demix_db_4.2\demix_db_4.2_tile_stats_DB_05_30_26.dbf';
  FUVfName := 'H:\demix_db_4.2\demix_db_4.2_mixed_fuv_DB_05_29_26.dbf';
  DiffDistFName := 'H:\demix_db_4.2\demix_db_4.2_diff_distrib_DB_05_30_26.dbf';
  OutName := 'H:\demix_db_4.2\demix_db_4.2_nMAE.dbf';
  *)

  if FileExists(StatsFName) and FileExists(FUVfName) and FileExists(DiffDistFName) then begin
     if OpenNumberedGISDataBase(StatDB,StatsFName) and OpenNumberedGISDataBase(FUVdb,FUVfName) and OpenNumberedGISDataBase(DDdb,DiffDistFName) then begin
        SetColorForProcessing;
        WriteLineToDebugFile('Tiles for Stats: ' + IntToStr(GISdb[StatDB].MyData.NumUniqueEntriesInDB('DEMIX_TILE')));
        WriteLineToDebugFile('Tiles for FUV: ' + IntToStr(GISdb[FUVdb].MyData.NumUniqueEntriesInDB('DEMIX_TILE')));
        WriteLineToDebugFile('Tiles for DistDiff: ' + IntToStr(GISdb[DDdb].MyData.NumUniqueEntriesInDB('DEMIX_TILE')));

        Results := tStringList.Create;
        Results.Add(ParamList);
        i := 0;
        GISdb[StatDB].MyData.First;
        while not GISdb[StatDB].MyData.eof do begin
           if (i mod 10 = 0) then begin
              WriteLineToDebugFile(IntToStr(succ(i)) + '/' + IntToStr(GISdb[StatDB].MyData.FiltRecsInDB));
              wmDEM.SetPanelText(2,IntToStr(succ(i)) + '/' + IntToStr(GISdb[StatDB].MyData.FiltRecsInDB),true);
           end;
           inc(i);
           TileName := GISdb[StatDB].MyData.GetFieldByNameAsString('DEMIX_TILE');
           AreaName := GISdb[StatDB].MyData.GetFieldByNameAsString('AREA');

           InitialFilters;
           if (Recs1 > 0) and (Recs2 > 0) then begin
              DoADEM('COP');
              DoADEM('ALOS');
              DoADEM('FATHOM');
              DoADEM('GEDTMV1_2');
           end;
           GISdb[StatDB].MyData.Next;
        end;
        StringList2CSVtoDB(Results,OutName);
        CloseSingleDB(StatDB);
        CloseSingleDB(FUVdb);
        CloseSingleDB(DDdb);
        SetColorForWaiting;
        wmDEM.SetPanelText(2,'',true);
     end;
  end
  else begin
     MessageToContinue('Missing files');
  end;
end {procedure PermformNAEtest};


var
   AreaDir,SourceDir,WGS_EGMdir,MergesDirFName : PathStr;
   AreaProgress : shortstring;


procedure WaterMaskDEM(aDEM,LCGrid : integer);
var
  Fixed : int64;
begin
    if ValidDEM(aDEM) and ValidDEM(LCGrid) then begin
       SimplifyLandCoverGrid(lcGrid);
       DEMGLb[lcGrid].MarkInRangeMissing(slcWater,slcWater,Fixed,false);
       MaskGridFromSecondGrid(aDEM,lcGrid,msSecondMissing);
       DEMGlb[aDEM].CheckMaxMinElev;
       DEMGLb[lcGrid].ReloadDEM;
    end;
end;


function OpenOneDEM(TileDir,aDEM : PathStr; LCGrid : integer = 0) : integer;
var
  gName : PathStr;
begin
    gName := TileDir + aDEM + '.tif';
    if FileExists(gName) then begin
       LoadNewDEM(Result,gName,false);
       WaterMaskDEM(Result,LCGrid);
       {$IfDef TrackOpenOneDEM} WriteLineToDebugFile('Initial ' + DEMglb[Result].AreaName + ' missing=' + RealToString(DEMGlb[Result].ComputeMissingDataPercentage(DEMGlb[Result].FullDEMGridLimits),-12,-2) + '%'); {$EndIf}
    end
    else begin
       {$IfDef RecordDEMIXOpenOneDEM} WriteLineToDebugFile('OpenOneDEM failure, missing ' + gName); {$EndIf}
       Result := 0;
    end;
end;


function GetTileNameFromFileName(AreaName : shortstring; fName : PathStr) : shortstring;

         function NZ_thirds(value : integer) : ANSIchar;
         begin
            if Value in [1..17] then Result := 'a'
            else if Value in [18..34] then Result := 'b'
            else Result := 'c';
         end;

var
   Easting,Northing,CountryCode : shortstring;
   East,North : Integer;
begin
   if AreaWithMergingFiles(AreaName) then begin
       CountryCode := UpperCase(copy(AreaName,1,3));
       if (CountryCode = 'CH_') then begin
          {
          swissalti3d_2023_2762-1154_2_2056_5728.tif
          }
          Easting := Copy(fName,18,3);
          Northing := Copy(fName,23,3);
          Result := AreaName + '_' + Easting + '-' + Northing;
       end;

       if (CountryCode = 'FR_') then begin
          fName := ExtractFileNameNoExt(fName);
          if Copy(fName,1,3) = 'LHD' then begin
          {
LHD_FXX_0419_6703_MNT_O_0M50_LAMB93_IGN69.tif
          }
             Result := ExtractFileNameNoExt(fName);
             Result[12] := '0';
             Result[17] := '0';
             Result := AreaName + '_' + Result;
          end
          else if Copy(fName,1,7) = 'RGEALTI' then begin
          {
          RGEALTI_MYT_0532_8588_MNT_RGM04UTM38S_MAYO53.asc
          RGEALTI_MTQ_0690_1638_MNT_WGS84UTM20_MART87.asc
          }
             Easting := Copy(fName,13,3);
             Northing := Copy(fName,18,3);
             Result := AreaName + '_' + Easting + '-' + Northing;
          end;
       end;

       if (CountryCode = 'NZ_') then begin //this is not yet running
          {
          DEM_BQ27_2025_1000_1701.tif
          //BQ27 is 1:50K map quad, which covers about 860 square km
          //tile names at the four corners of 50K quads
          //  CE11_1000_5050     CE12_1000_5001
          //  CF11_1000_0150     CF12_1000_0101
          }
          East := StrToInt(Copy(fName,22,2));
          North := StrToInt(Copy(fName,20,2));
          Result := AreaName + '_' + Nz_thirds(East) + '-' + Nz_thirds(North);
       end;
   end
   else Result := fName;
end;


function GetCollections(Dir : PathStr) : tStringList;
var
   DBversion,PossColl : shortstring;
   i : integer;
begin
   {$IfDef RecordDEMIXCollections} writeLineToDebugFile('GetCollections, DEMIX_baseDir=' + Dir); {$EndIf}
   dbVersion := UpperCase(LastSubDir(Dir));
   Dir := UpperCase(Dir);
   Result := GetSubDirsInDirectory(Dir);
   for I := pred(Result.Count) downto 0 do begin
      PossColl := UpperCase(Result.Strings[i]);
      if not ANSIcontainsText(PossColl,dbVersion) then begin
         Result.Delete(i);
      end;
   end;
   {$IfDef RecordDEMIXCollections} writeLineToDebugFile('Collections=' + IntToStr(Result.Count)); {$EndIf}
end;


procedure TileCharacterization;
//hard coded for the three versions of DEMIX DB
const
   MaxPossBins = 9;     //in each direction
   DB2 = 2;
   DB3 = 3;
   DB4 = 4;
   World = 1;
   IncludeDBVersions = false;
var
   Bins : array[1..4,1..MaxPossBins,1..MaxPossBins] of int64;
   Filters1,Labels1,Lowers1,Uppers1,Filters2,Labels2,Lowers2,Uppers2 : tStringList;
   NumThere : array[1..4] of int32;
   Param1,Param2 : shortstring;
   i,j,k,db,PieSlices : integer;


   procedure UpdataBin(Sample : integer; Value1,Value2 : float32);
   var
      k : integer;
   begin
      for k := 0 to pred(Lowers1.Count) do begin
         if (Value1 >= StrToFloat(Lowers1.strings[k])) and (Value1 < StrToFloat(Uppers1.strings[k])) then i := succ(k);
      end;
      for k := 0 to pred(Lowers2.Count) do begin
         if (Value2 >= StrToFloat(Lowers2[k])) and (Value2 < StrToFloat(Uppers2[k])) then j := succ(k);
      end;
      inc(Bins[Sample,i,j]);
   end;


   procedure ProcessTable(Sample,db : integer);
   begin
     NumThere[Sample] := GISdb[DB].MyData.FiltRecsInDB;
     GISdb[DB].EmpSource.Enabled := false;
     GISdb[DB].MyData.First;
     while not GISdb[DB].MyData.eof do begin
        UpdataBin(Sample,GISdb[DB].MyData.GetFieldByNameAsFloat(Param1),GISdb[DB].MyData.GetFieldByNameAsFloat(Param2));
        GISdb[DB].MyData.Next;
     end;
   end;


   procedure ProcessGrid(Grid1,Grid2 : integer);
   var
      x,y,NewGrid : integer;
      z1,z2 : float32;
      fName : PathStr;
   begin
       fName := Param1 + '_' + Param2;
       NewGrid := DEMglb[Grid1].CloneAndOpenGridSetMissing(ByteDEM, fName, euIntCode);
       for x := 0 to pred(DEMglb[Grid1].DEMheader.NumCol) do begin
          for y := 0 to pred(DEMglb[Grid1].DEMheader.NumRow) do begin
             if DEMglb[Grid1].GetElevMetersOnGrid(x,y,z1) then begin
                if DEMglb[Grid2].GetElevMetersOnGrid(x,y,z2) then begin
                   inc(NumThere[World]);
                   UpdataBin(World,z1,z2);
                   DEMglb[NewGrid].SetGridElevation(x,y,i + 10 * j);
                end;
             end;
          end;
       end;
       DEMglb[NewGrid].CheckMaxMinElev;
       fName := MDtempDir + fName + '.tif';
       DEMglb[NewGrid].SaveAsGeotiff(fName);
   end;

var
   aLine : shortstring;
   lc,grid_slope,grid_lc, db_v2,db_v3,db_v4 : integer;
   fName,BottomLegendfName : PathStr;
   bmp : tMyBitmap;
   Findings,Colors,LegendEntries : tStringList;
begin {procedure TileCharacterization;}
   ImportLandParamFiltersLong(DEMIXSettingsDir + 'filters_avg_slope_6_cat.dbf',Filters1,Labels1,Lowers1,Uppers1);

   if IncludeDBVersions then begin
       fName := 'J:\wine_contest\wine_contest_database\demix_database_diff_distrib_v2.dbf';
       OpenNumberedGISDataBase(db_v2,fName,true);
       GISdb[db_v2].ApplyGISFilter('CRITERION=' + QuotedStr('ELVD_RMSE') + ' AND LAND_TYPE=' + QuotedStr('ALL'));
       fName := 'J:\wine_contest\wine_contest_database\Geo_fuv_db_3.dbf';
       OpenNumberedGISDataBase(db_v3,fName,true);
       GISdb[db_v3].ApplyGISFilter('CRITERION=' + QuotedStr('ELEV'));
       fName := 'J:\wine_contest\wine_contest_database\UTM_diff_distrib_DB_10_02_25.dbf';
       OpenNumberedGISDataBase(db_v4,fName,true);
       GISdb[db_v4].ApplyGISFilter('CRITERION=' + QuotedStr('ELVD_RMSE'));
   end;

   fName := 'J:\wine_contest\wine_contest_database\average_tile_slope.tif';
   grid_slope := OpenNewDEM(fName,false);
   Param1 := 'AVG_SLOPE';

   for lc := 2 to 2 do begin
       NumThere[4] := 0;
        for k := 1 to 4 do begin
           for I := 1 to MaxPossBins do begin
              for j := 1 to MaxPossBins do begin
                 Bins[k,i,j] := 0;
              end;
           end;
        end;

       if (lc = 2)  then begin
          Param2 := 'BARREN_PC';
          fName := 'J:\wine_contest\wine_contest_database\barren_percent.tif';
          ImportLandParamFiltersLong(DEMIXSettingsDir + 'filters_barren_pc.dbf',Filters2,Labels2,Lowers2,Uppers2);
       end
       else if (lc = 3)  then begin
          Param2 := 'FOREST_PC';
          fName := 'J:\wine_contest\wine_contest_database\forest_percent.tif';
          ImportLandParamFiltersLong(DEMIXSettingsDir + 'filters_forest_pc.dbf',Filters2,Labels2,Lowers2,Uppers2);
       end
       else if (lc = 4)  then begin
          Param2 := 'URBAN_PC';
          fName := 'J:\wine_contest\wine_contest_database\urban_percent.tif';
          ImportLandParamFiltersLong(DEMIXSettingsDir + 'filters_urban_pc.dbf',Filters2,Labels2,Lowers2,Uppers2);
       end;

       grid_lc := OpenNewDEM(fName,false);

       if IncludeDBVersions then begin
           ProcessTable(DB2,db_v2);
           ProcessTable(DB3,db_v3);
           ProcessTable(DB4,db_v4);
       end;

       ProcessGrid(Grid_slope,Grid_lc);

       Findings := tStringList.Create;
       if IncludeDBVersions then begin
          Findings.Add('Label1,Label2,FILTER1,FILTER2,X,Y,DB_V2_N,DB_V3_N,DB_v4_N,WORLD_N,DB_V2_PC,DB_V3_PC,DB_v4_PC,WORLD_PC');
       end
       else begin
          Findings.Add('Label1,Label2,FILTER1,FILTER2,X,Y,WORLD_N,WORLD_PC');
       end;

       if IncludeDBVersions then PieSlices := 4 else PieSlices := 1;

       for I := 0 to pred(Labels1.Count) do begin
          for j := 0 to pred(Labels2.Count)  do begin
             aline := Labels1[i] + ',' + Labels2[j] + ',' + Filters1[i] + ',' + Filters2[j] + ',' + IntToStr(succ(i)) +  ',' + IntToStr(succ(j));
             for k := 1 to PieSlices do begin
                 Aline := aLine + ',' + RealToString(Bins[k,succ(i),succ(j)],-12,-4);
              end;
             for k := 1 to PieSlices do begin
                 Aline := aLine + ',' + RealToString(100 * Bins[k,succ(i),succ(j)] / NumThere[k],-12,-4);
              end;
              Findings.Add(aline);
           end;
        end;

        LegendEntries := tStringList.Create;
        LegendEntries.Add('World land area (n=~1.5 million)');
        if IncludeDBVersions then begin
           LegendEntries.Add('DEMIX DB v2 (n=216)');
           LegendEntries.Add('DEMIX DB v3 (n=3462)');
           LegendEntries.Add('DEMIX DB v4 (n=1510)');
        end;

        Colors := tStringList.Create;
        Colors.Add(IntToStr(clBlue));
        Colors.Add(IntToStr(clRed));
        Colors.Add(IntToStr(clMaroon));
        Colors.Add(IntToStr(clLime));

        bmp := MakeLegend(LegendEntries,Colors);
        BottomLegendFName := MDTempDir + 'tile_characteristics.bmp';
        SaveBitmap(bmp,BottomLegendFName);

        fName := MDTempDir + Param2 + 'Tile_characteristics.dbf';
        db := PetDBUtils.StringList2CSVtoDB(Findings,fName);
        if IncludeDBVersions then begin
            DEMIX_graphs.TileCharacteristicsPieGraph(db,Labels1,Labels2,1,true,BottomLegendFName);
            DEMIX_graphs.TileCharacteristicsPieGraph(db,Labels1,Labels2,2.5,true,BottomLegendFName);
            DEMIX_graphs.TileCharacteristicsPieGraph(db,Labels1,Labels2,25,false,BottomLegendFName);
        end
        else begin
            DEMIX_graphs.TileCharacteristicsPieGraph(db,Labels1,Labels2,round(GISdb[db].MyData.FindFieldMax('WORLD_PC')),false,BottomLegendFName);
        end;
        CloseSingleDEM(grid_lc);
   end;
end {procedure TileCharacterization};


procedure InventoryFilesIn10kMerges(OptionToDelete : boolean = false);
var
   thePath,fName,TestDir : PathStr;
   theFiles,TheResults,Areas,TileList,TheTests : tStringList;
   DeleteBelow : integer;

   procedure RunThrough(DeleteBelow : integer);
   var
      CountryCode, AreaName,wgs_egm : shortstring;
      j,k : integer;
   begin
      TheResults := tStringList.Create;
      TheResults.Add('AREA,DEMIX_TILE,MERGE_FILES,WGS_EGM,REF_TEST');
       for j := 0 to pred(Areas.Count) do begin
           AreaName := Areas.Strings[j];
           {$IfDef RecordDEMIX} WriteLineToDebugFile(AreaName); {$EndIf};
           //AreaDirectoryNames(AreaName,AreaDir,WGS_EGMdir,SourceDir,MergesDirFName);
           CountryCode := copy(AreaName,1,3);
           if AreaWithMergingFiles(AreaName) then begin
              TileList := tStringList.Create;
              TileList := GetSubDirsInDirectory(MergesDirFName);
              {$IfDef RecordDEMIX} WriteLineToDebugFile('Tiles=' + IntToStr(TileList.Count) + ' in ' + MergesDirFName); {$EndIf};
              if (TileList.Count > 0) then begin
                  for k := 0 to pred(TileList.Count) do begin
                     thePath := MergesDirFName + TileList.Strings[k] + '\';
                     {$IfDef RecordDEMIX} WriteLineToDebugFile(thePath); {$EndIf};
                     if ValidPath(thePath) then begin
                         TheFiles := tStringList.Create;
                         Petmar.FindMatchingFiles(ThePath,'*.tif',TheFiles,2);
                         if (TheFiles.Count = 0) then Petmar.FindMatchingFiles(ThePath,'*.asc',TheFiles,2);
                         {$IfDef RecordDEMIX} WriteLineToDebugFile('Files=' + IntToStr(TheFiles.Count) + ' in ' + thePath); {$EndIf};
                         if OptionToDelete and (TheFiles.Count < DeleteBelow) then begin
                            //thePath := MDDef.DEMIX_BaseDir + AreaName + TileList.Strings[k];
                            System.IOUtils.TDirectory.Delete(ThePath + '\',true);
                         end
                         else begin
                            fName := wgs_egmDir + TileList.Strings[k] + '.tif';
                            if FileExists(fName) then wgs_egm := 'Yes' else wgs_egm := 'NO';
                            TestDir := AreaDir + TileList.Strings[k] + '_ref_test_dem\';
                            TheTests := tStringList.Create;
                            if ValidPath(TestDir) then begin
                               Petmar.FindMatchingFiles(TestDir,'*.tif',TheTests,1);
                            end;
                            TheResults.Add(AreaName + ',' + TileList.Strings[k] + ',' + IntToStr(TheFiles.Count) + ',' + wgs_egm + ',' + IntToStr(TheTests.Count));
                            TheTests.Destroy;
                         end;
                         TheFiles.Destroy;
                     end;
                  end {for k};
              end {if (TileList.Count > 0)};
              TileList.Destroy;
           end {if CountryCod};
        end {for j};
        fName := NextFileNumber(MDtempDir,'MergeFileCount','.dbf');
        PetDBUtils.StringList2CSVtoDB(TheResults,fName);
   end;


begin {procedure InventoryFilesIn10kMerges}
   GetDOSPath('Base data directory',MDDef.DEMIX_BaseDir);
   {$IfDef RecordDEMIX} WriteLineToDebugFile('InventoryFilesIn10kMerges in ' + MDDef.DEMIX_BaseDir); {$EndIf};
   Areas := DEMIX_GetListOfAreas(MDDef.DEMIX_BaseDir);
   if (Areas.Count > 0) then begin
       {$IfDef RecordDEMIX} WriteLineToDebugFile('Areas=' + IntToStr(Areas.Count)); {$EndIf};
       RunThrough(0);
       if OptionToDelete then begin
          DeleteBelow := 50;
          ReadDefault('Delete tiles with fewer files to merge',DeleteBelow);
          if DeleteBelow > 0 then RunThrough(DeleteBelow);
       end;
   end;
   Areas.Destroy;
end;


procedure RemovePartialTilesBefore10kMergesDownload;
//takes a text file with DEMs that will be downloaded, and removes those that will in a partially full 10x10 km tile
//creates lists for DSM and DTM
//intended for French data, with very slow downloads of very HRDEM
var
   ListOfFiles,ThisTileFiles,FullTileFiles : tStringList;
   fName,AreaDir : PathStr;
   TileName,CheckTileName,AreaName,ChangeFrom,ChangeTo,SaveName{,TStr} : ANSIstring;
   j,FilesNeeded : integer;
begin
   FilesNeeded := 90;
   ReadDefault('Files needed in tile',FilesNeeded);
   repeat
       if Petmar.GetFileFromDirectory('list of files','*.txt',SaveName) then begin
          SetColorForProcessing;
          AreaName := ExtractFileNameNoExt(SaveName);
          AreaDir := ExtractFilePath(SaveName) + AreaName + '\';
          SafeMakeDir(AreaDir);
          ThisTileFiles := tStringList.Create;
          FullTileFiles := tStringList.Create;
          FullTileFiles.Sorted := true;
          FullTileFiles.Duplicates := dupIgnore;
          ListOfFiles := tStringList.Create;
          ListOfFiles.LoadFromFile(SaveName);
          {$IfDef RecordDEMIXMerges} HighLightInDebugFile('At start files=' + IntToStr(ListOfFiles.Count)); {$EndIf}
          repeat
             TileName := AfterSpecifiedString(ListOfFiles.Strings[0],'FILENAME=');
             TileName := GetTileNameFromFileName(AreaName,ExtractFileName(TileName));
             for j := pred(ListOfFiles.Count) downto 0 do begin
                 CheckTileName := AfterSpecifiedString(ListOfFiles.Strings[j],'FILENAME=');
                 CheckTileName := GetTileNameFromFileName(AreaName,ExtractFileName(CheckTileName));
                 if (TileName = CheckTileName) then begin
                    ThisTileFiles.Add(ListOfFiles.Strings[j]);
                    ListOfFiles.Delete(j);
                 end;
             end;
             if (ThisTileFiles.Count > FilesNeeded) then begin
                for j := 0 to pred(ThisTileFiles.Count) do begin
                   fName := ThisTileFiles.strings[j];
                   FullTileFiles.Add(fName);
                   if UpperCase(Copy(AreaName,1,3)) = 'FR_' then begin
                       if ANSIcontainsText(fName,'MNT') then begin
                         ChangeFrom := 'MNT';
                         ChangeTo := 'MNS';
                       end
                       else begin
                         ChangeFrom := 'MNS';
                         ChangeTo := 'MNT';
                       end;
                       fName := StringReplace(fName,ChangeFrom,ChangeTo,[rfReplaceAll, rfIgnoreCase]);
                       FullTileFiles.Add(fName);
                   end;
                end;
                {$IfDef RecordDEMIXMerges} WriteLineToDebugFile(TileName + '  saved files=' + IntToStr(ThisTileFiles.Count)); {$EndIf}
             end
             else begin
                 {$IfDef RecordDEMIXMerges} WriteLineToDebugFile(TileName + '  Discard files=' + IntToStr(ThisTileFiles.Count)); {$EndIf}
             end;
             ThisTileFiles.Clear;
          until (ListOfFiles.Count = 0);
          //HighLightInDebugFile('Final files=' + IntToStr(ListOfFiles.Count));
          ListOfFiles.Destroy;
          ThisTileFiles.Destroy;
          FullTileFiles.SaveToFile(SaveName);
          FullTileFiles.Destroy;
          SetColorForWaiting;
       end;
   until not AnswerIsYes('Another area');
end {procedure RemovePartialTilesBefore10kMergesDownload};



procedure MoveSmallTilesInto10KTiles;
//tiles must be in area folder
//must be from a country that is covered
//moves files into folders in the merges directory
var
   thePath,fName,TilePath{FullDir{,NewDir} : PathStr;
   theFiles : tStringList;
   AreaName : shortstring;
   i : Integer;
begin
   repeat
       if not GetDosPath('Area with small tiles to put into 10x10 tile files',ThePath) then exit;
       fName := LastSubDir(ThePath);
       if (fname[3] <> '_') then begin
          MessageToContinue('no country code');
       end
       else begin
           ShowHourglassCursor;
           AreaName := LastSubDir(ThePath);
           if AreaWithMergingFiles(AreaName) then begin
             MergesDirFName := ThePath + 'merges\';
             TheFiles := tStringList.Create;
             Petmar.FindMatchingFiles(ThePath,'*.tif',TheFiles,1);
             if (TheFiles.Count = 0) then Petmar.FindMatchingFiles(ThePath,'*.asc',TheFiles,1);
             if (TheFiles.Count > 0) then begin
               StartProgress('Segregate 10x10 tiles');
               SafeMakeDir(MergesDirFName);
               for i := 0 to pred(TheFiles.Count) do begin
                  if (i mod 10 = 0) then UpdateProgressBar(i/TheFiles.Count);
                  fName := theFiles.Strings[i];
                  TilePath := MergesDirFName + GetTileNameFromFileName(AreaName,fName) + '\';
                  SafeMakeDir(TilePath);
                  Petmar.MoveFile(fName,TilePath + ExtractFileName(fName));
               end;
               EndProgress;
             end;
             FreeAndNil(TheFiles);
           end
           else begin
              MessageToContinue('Not implemented yet for country ' + AreaName);
           end;
       end;
       EndProgress;
   until not AnswerIsYes('Another area');
end {procedure MoveSmallTilesInto10KTiles};



procedure PrepList10x10kmTiles;
//source code must be changed for every data set
//this prepares a list of tiles from the mapping agency that will make up a 10x10 km tile
//baseline is the name of one of the small tiles that is within the 10x10 km area desired
//listname is the name for the tile, which must start with NN_, with NN the country code
//for Germany, follow NN_ with a code for the province
//Pos1 and Pos2 are the character postions to change to move the tile by 1 km
//after creation, download all files and place them in a folder named ListName
var
   BaseLink : shortstring;
   Pos1,Pos2 : integer;
   ListName : PathStr;

         procedure DoOne;
         var
            i,j : AnsiChar;
            sl : tStringList;
         begin
            sl := tStringList.Create;
            for i := '0' to '9' do begin
               for j := '0' to '9' do begin
                  BaseLink[Pos1] := i;
                  BaseLink[Pos2] := j;
                  sl.add(BaseLink);
               end;
            end;
            SafeMakeDir('c:\temp\');
            sl.SaveToFile('c:\temp\' + ListName);
            sl.Destroy;
         end;

         procedure RhinelandPalatinate;
         begin
            { Rhineland-Palatinate
            https://geobasis-rlp.de/data/dgm1/current/tif/dgm01_32_323_5516_1_rp.tif'}
            // 32 is UTM zone
            //323nnn is easting
            //5516nnn is northing
               BaseLink := 'https://geobasis-rlp.de/data/dgm1/current/tif/dgm01_32_323_5516_1_rp.tif';
               ListName := 'de_rh_dgm01_32_323_5516.txt';
               Pos1 := 58;
               Pos2 := 63;
         end;

         procedure Saxony;
         begin
            {Saxony
            https://geocloud.landesvermessung.sachsen.de/index.php/s/9JHEbMApfuHxkiF/download?path=%2F&files=dgm1_33321_5598_1_sn_tiff.zip       }
               //33440 is zone 33, 440nnn easting
               //5633 is 5630nnn northing
               //BaseLink := 'https://geocloud.landesvermessung.sachsen.de/index.php/s/9JHEbMApfuHxkiF/download?path=%2F&files=dgm1_33440_5633_1_sn_tiff.zip';
            { older download location
            https://geocloud.landesvermessung.sachsen.de/index.php/s/9JHEbMApfuHxkiF/download?path=%2F&files=dgm1_33440_5633_1_sn_tiff.zip}
               //Pos1 := 107;
               //Pos2 := 112;

            {
            https://geocloud.landesvermessung.sachsen.de/public.php/dav/files/fMpooL3MQMsZdTk/dgm1_33402_5655_1_sn_tiff.zip}
               //BaseLink := 'https://geocloud.landesvermessung.sachsen.de/public.php/dav/files/fMpooL3MQMsZdTk/dgm1_33402_5655_1_sn_tiff.zip';
               BaseLink := 'https://geocloud.landesvermessung.sachsen.de/public.php/dav/files/fMpooL3MQMsZdTk/dgm1_33327_5694_1_sn_tiff.zip';
               ListName := 'de_sx_dgm1_3332_569.txt';
               Pos1 := 92;
               Pos2 := 97;
         end;

         procedure Bavaria;
         begin
        {Bavaria
        https://download1.bayernwolke.de/a/dgm/dgm1/654_5260.tif  }
        //654 is 654nnn easting
        //5260 is 5260nnn northing
           //BaseLink := 'https://download1.bayernwolke.de/a/dgm/dgm1/654_5260.tif';
           BaseLink := 'https://download1.bayernwolke.de/a/dgm/dgm1/693_5334.tif';
           ListName := 'de_bv_dgm1_693_5334.txt';
           Pos1 := 47;
           Pos2 := 52;
         end;

begin
   //Saxony;
   //Bavaria;
   RhinelandPalatinate;
   DoOne;
end {procedure PrepList10x10kmTiles};



 procedure MakeTestDEM(aDEM: shortstring; var TestDEM : integer; SourceEGMName,TestName : PathStr);


        function DatumShiftAlos(DEM : integer; aDEM : shortstring; gName : PathStr) : integer;
        var
           s_SRSstring,t_srsstring : shortstring;
           tName: PathStr;
        begin
           if (aDEM = 'ALOS') and (DEMGlb[DEM].DEMHeader.VerticalCSTypeGeoKey <> VertCSEGM2008) then begin
               tName := MDtempDir + aDEM + '.tif';
               DEMglb[DEM].SaveAsGeotiff(tName);
               CloseSingleDEM(DEM);
               s_SRSstring := ' -s_srs EPSG:4326+' + IntToStr(VertCSEGM96);
               t_srsstring := ' -t_srs EPSG:4326+' + IntToStr(VertCSEGM2008);
               CompositeDatumShiftWithGDAL(tName,gName,s_SRSstring,t_srsstring);
               LoadNewDEM(Result,gName,false);
               DEMglb[Result].SaveAsGeotiff(gName);
               {$IfDef TrackVerticalDatum} WriteLineToDebugFile('DatumShiftALOS ' + aDEM + ' vdatum=' + IntToStr(DEMglb[Result].DEMheader.VerticalCSTypeGeoKey)); {$EndIf}
          end
          else Result := DEM;
        end;

 var
    {$If Defined(TimeMakeMaps)} Stopwatch : TStopwatch; {$EndIf}
    bb : sfBoundBox;
 begin {procedure MakeTestDEM}
    if FileExists(SourceEGMName) then begin
        {$IfDef RecordDEMIXMakeTestEveryDEM} WriteLineToDebugFile('Create test DEM ' + TestName); {$EndIf};
        wmDEM.SetPanelText(0,TimeToStr(Now),true);
        GeotiffBoundingBoxGeo(SourceEGMName,bb);

        {$If Defined(TimeMakeMaps)} Stopwatch := TStopwatch.StartNew; {$EndIf}
        if IsThisWebExtractDEM(aDEM) then begin
            {$IfDef RecordDEMIXMakeTestEveryDEM} WriteLineToDebugFile('Web extract ' + TestName); {$EndIf};
            TestDEM := WebExtractGEDTMorEDTM(aDEM,bb,TestName,false);
        end
        else begin
           {$IfDef RecordDEMIXMakeTestEveryDEM} WriteLineToDebugFile('Map library ' + TestName); {$EndIf};
           TestDEM := LoadMapLibraryBox(true,bb,GetTestDEMLongName(aDEM),false);
           if ValidDEM(TestDEM) then begin
               if (aDEM = 'ALOS') and (DEMGlb[TestDEM].DEMHeader.VerticalCSTypeGeoKey <> VertCSEGM2008) then begin
                  TestDEM := DatumShiftAlos(TestDEM,aDEM,TestName);
               end;
               DEMGlb[TestDEM].DEMHeader.VerticalCSTypeGeoKey := VertCSEGM2008;
               DEMGlb[TestDEM].SaveGridSubsetGeotiff(TestName,DEMGlb[TestDEM].SpecifyDEMGridLimitsFromGeoBoundBox(bb));
           end
           else begin
              {$IfDef RecordDEMIX} WriteLineToDebugFile('Could not load ' + TestName + '   for ' + sfBoundBoxToString(bb)); {$EndIf};
           end;
           wmDEM.SetPanelText(1,AreaProgress,true);  //since library load might overwrite
        end;
        {$If Defined(TimeMakeMaps)} WriteLineToDebugFile('Make test DEM ' + TestName + '   ' + RealToString(Stopwatch.Elapsed.TotalSeconds,-12,-4) + ' sec'); {$EndIf}
        {$IfDef RecordDEMIXMakeTest} if not ValidDEM(TestDEM) then WriteLineToDebugFile('Failure to create ' + TestName); {$EndIf};
    end
    else begin
        {$IfDef RecordDEMIXMakeTest} WriteLineToDebugFile('No valid source DEM for ' + TestName); {$EndIf};
    end;
 end {procedure MakeTestDEM};


procedure MakeReferenceDEM(aDEM : shortstring; var TestDEM,RefDEM,SourceDEM : integer; TestName,RefName,TestDir,SourceEGMName : PathStr; DEMProgress : shortstring = '');
var
   SpacingArcSec : float32;
   NewHeader : tDEMHeader;
   Mode,SecondMode : shortstring;
   {$If Defined(TimeMakeMaps)} Stopwatch : TStopwatch; {$EndIf}

   function InsureTestDEMOpen : boolean;
   begin
      if not ValidDEM(TestDEM) then begin
         if FileExists(TestName) then begin
            {$IfDef RecordDEMIXMakeRefFull} WriteLineToDebugFile('Need to load test DEM ' + TestName); {$EndIf};
            LoadNewDEM(TestDEM,TestName,false);
            {$IfDef RecordDEMIXMakeRef} if not ValidDEM(TestDEM) then WriteLineToDebugFile('Ref DEM creation, problem loading ' + TestName); {$EndIf};
         end
         else begin
            {$IfDef RecordDEMIX} HighLightInDebugFile('Ref DEM creation, missing' + TestName); {$EndIf};
         end;
      end;
      Result := ValidDEM(TestDEM);
   end;

    procedure MakeThisReferenceDEM;
    var
       NPts : int64;
    begin
        if (not FileExists(RefName)) and ValidDEM(SourceDEM) and ValidDEM(TestDEM) then begin
            {$IfDef RecordDEMIXMakeRefFull} WriteLineToDebugFile('Source ' + DEMglb[SourceDEM].AreaName + '  ' + DEMglb[SourceDEM].zRange); {$EndIf};
            RefDEM := DEMGlb[TestDEM].ResaveNewElevationPrecision(fcSaveFloatingPoint);
            if ValidDEM(RefDEM) then begin
               DEMglb[RefDEM].MarkAboveMissing(-9999,NPts,false);            //entire DEM missing to start with
               ResampleByAveraging(false,SourceDEM,RefName,RefDEM);  //mean aggregate new reference DEM
               {$IfDef RecordDEMIXMakeRefFull} WriteLineToDebugFile('Source ' + DEMglb[RefDEM].AreaName + '  ' + DEMglb[RefDEM].zRange); {$EndIf};
            end
            else begin
               {$IfDef RecordDEMIX} HighLightInDebugFile('Missing ref DEM for' + RefName); {$EndIf};
            end;
        end;
    end;

begin {procedure MakeReferenceDEM}
   if (aDEM = 'COP') or (aDEM= 'ALOS') or (aDEM = 'FATHOM') then begin
      SecondMode := '';
      if (aDEM = 'FATHOM') then Mode := 'srtm'
      else if (aDEM = 'COP') then begin
         Mode := 'cop';
         if not InsureTestDEMOpen then exit;
         SpacingArcSec := DEMGlb[TestDEM].DEMHeader.DEMxSpacing * 3600;
         if (SpacingArcSec < 1.01) then exit;
      end
      else if (aDEM= 'ALOS') then begin
         Mode := 'alos';
         if not InsureTestDEMOpen then exit;
         SpacingArcSec := DEMGlb[TestDEM].DEMHeader.DEMxSpacing * 3600;
         if (SpacingArcSec > 1.5) then SecondMode := 'alos1';
      end;
      RefName := TestDir + 'ref_' + Mode + '.tif';
      if FileExists(RefName) then begin
         DeleteFileIfExists(RefName);
      end;
      RefName := IdentifyDEMIXtileAsDTMorDSM(ExtractFileNameNoExt(SourceEGMName));
      if (RefName = '') then begin
         HighLightInDebugFile('ID fail for RefName' + SourceEGMName);
      end;
      RefName := TestDir + 'ref_' + RefName + '_' + Mode + '.tif';
      if (not FileExists(RefName)) then begin
          {$If Defined(TimeMakeMaps)} Stopwatch := TStopwatch.StartNew; {$EndIf}
          if not InsureTestDEMOpen then exit;
          if not ValidDEM(SourceDEM) then begin
             if FileExists(SourceEGMName) then begin
                {$IfDef RecordDEMIXMakeRefFull} WriteLineToDebugFile('Need to load source DEM ' + SourceEGMName); {$EndIf};
                LoadNewDEM(SourceDEM,SourceEGMName,false);
             end;
          end;
          if ValidDEM(SourceDEM) and ValidDEM(TestDEM) then begin
              wmDEM.SetPanelText(3,DEMProgress + ' Ref DEM ' + Mode,true);
              {$IfDef RecordDEMIXMakeRefFull} WriteLineToDebugFile('Create ref DEM ' + RefName); {$EndIf};
              //SpacingArcSec := DEMGlb[TestDEM].DEMHeader.DEMxSpacing * 3600;
              if (SecondMode <> '') then begin
                  //first make high latitude version
                 RefName := TestDir + 'ref_dtm_' + Mode + '.tif';
                 MakeThisReferenceDEM;
                 NewHeader := DEMglb[TestDEM].DEMheader;
                 CloseSingleDEM(TestDEM);
                 //now make 1 sec low latitude, for the edit DTMs that don't change the x spacing
                 NewHeader.NumCol := 2 * NewHeader.NumCol;
                 NewHeader.DEMxSpacing := 0.5 * NewHeader.DEMxSpacing;
                 RefName := TestDir + 'ref_dtm_' + SecondMode + '.tif';
                 CreateOpenAndZeroNewDEM(true,NewHeader,TestDEM,'ALOS_geometry_1sec',InitDEMmissing);
              end;
              MakeThisReferenceDEM;
          end
          else begin
             {$IfDef RecordDEMIX} if not ValidDEM(SourceDEM) then HighLightInDebugFile('Ref DEM creation, missing SourceEGM ' + SourceEGMName); {$EndIf};
             {$IfDef RecordDEMIX} if not ValidDEM(TestDEM) then HighLightInDebugFile('Ref DEM creation, missing Test DEM ' + TestName); {$EndIf};
          end;
         {$If Defined(TimeMakeMaps)} WriteLineToDebugFile('Make ref DEM ' + RefName + '   ' + RealToString(Stopwatch.Elapsed.TotalSeconds,-12,-4) + ' sec'); {$EndIf}
      end;
   end;
   wmDEM.SetPanelText(3,'',true);
end {procedure MakeReferenceDEM};


procedure Inventory15mFiles(AreaName : ShortString; var Report : tStringList);
// Option = udInventory15m
var
   Tiles : tStringList;
   CopName,ALOSname,FathomName,Ref15mName,DownFName,LocalFile,TileName,LCName,
   Area15mDir,TileDir,subName,HRDEMname,tname : PathStr;
   i,SourceDEM,DEM15m,DEM : integer;
   Missing,Found,Ext : shortstring;
   Range,Min,Max : float32;
begin
   Area15mDir := MDDef.DEMIX_BaseDir + 'aa_DEM15m\' + AreaName + '\';
   if ValidPath(Area15mDir) then begin
      Tiles := GetSubDirsInDirectory(Area15mDir);
      //RemoveNonMatchingFiles(Tiles,'DTM');
      for I := 0 to pred(Tiles.Count) do begin
         TileName := UpperCase(Tiles.Strings[i]);
         if (Copy(TileName,1,3) <> 'AA_') and (Copy(TileName,1,3) <> 'DB_') then begin
            TileDir := Area15mDir + TileName + '\';
            Ext := IdentifyDEMIXtileAsDTMorDSM(TileName);
            subName := TileDir + 'GEM15_' + Ext + '.tif';
            CopName := TileDir + 'cop.tif';
            ALOSname := TileDir + 'alos.tif';
            FathomName := TileDir + 'fathom.tif';
            Ref15mName := TileDir + 'ref_' + Ext + '.tif';
            LCName := TileDir + 'landcover.tif';
            Range := Geotiff_ElevRange(Ref15mName,Min,Max);
            Missing := '';
            if FileExists(subName) and FileExists(CopName) and FileExists(ALOSname) and FileExists(FathomName) and FileExists(Ref15mName) and FileExists(LCName) then begin
               Found := 'Yes';
            end
            else begin
               if not FileExists(subName) then Missing := Missing + ' GEM15_' + Ext;
               if not FileExists(CopName) then Missing := Missing + ' COP';
               if not FileExists(ALOSname) then Missing := Missing + ' ALOS';
               if not FileExists(FathomName) then Missing := Missing + ' FATHOM';
               if not FileExists(Ref15mName) then Missing := Missing + ' REF_' + Ext;
               if not FileExists(LCName) then Missing := Missing + ' Landcover';
               Found := 'NO';
               //Report.Add(AreaName + ',' + TileName + ',' + 'NO' + ',' + Missing);
            end;
            Report.Add(AreaName + ',' + TileName + ',' + Found + ',' + RealToString(Range,-12,-2) + ',' + Missing);
            if (Range < 1) then begin
               DeleteFileIfExists(subName);
               DeleteFileIfExists(CopName);
               DeleteFileIfExists(ALOSname);
               DeleteFileIfExists(FathomName);
               DeleteFileIfExists(Ref15mName);
               DeleteFileIfExists(LCName);
            end;
         end;
      end;
      Tiles.Destroy;
   end;
end;


procedure Inventory15mCSVfiles(StartDir : PathStr; AreaName : ShortString; var Report : tStringList);
// Option = udInventoryCSV15m
var
   aline : shortstring;
begin
   aLine := AreaName;
   if FileExists(StartDir + 'aa_tile_stats\' + AreaName + '_tile_stats.csv') then aline := aline + ',Yes' else aline := aline + ',NO';
   if FileExists(StartDir + 'aa_diff_dist_results\' + AreaName + '_diff_dist.csv') then aline := aline + ',Yes' else aline := aline + ',NO';
   if FileExists(StartDir + 'aa_fuv_results\' + AreaName + '_fuv_results.csv') then aline := aline + ',Yes' else aline := aline + ',NO';
   Report.Add(aline);
end;


function MakeSourceHRDEM_WGS84_EGM2008 : boolean;
// Option = udWGSEGM2008
//this will nominally be 1 m resolution based on source data

{$Define TrackWGS84_EGM2008}

     function MergeTo10x10andPerformDatumShift(AreaName : shortstring; TilesInArea : integer; TheFiles : tStringList) : boolean;
     var
        i : integer;
        UTM_Tile,VertEPSG,HorizEPSG,ProjName,OldTile : shortstring;
        ThisTileFiles : tStringList;
        MergefName,TestDir,SourceEGMName,MergeDir : PathStr;

              function DatumShift(fName : PathStr) : boolean;
              var
                 UTMzone : integer;
                 UTMzoneStr : shortstring;
                 LatHemi : char;
                 Lat,Long : float64;
              begin
                  {$IfDef TrackWGS84_EGM2008}WriteLineToDebugFile('Datum shift in: ' + FName); {$EndIf};
                  wmDEM.SetPanelText(3,'Datum shift source ref DTM',true);
                  Result := true;
                  if GetVertHorizDatums(AreaName,fName,HorizEPSG,VertEPSG,UTMzoneStr) then begin
                     {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('GetVertHorizDatums success: ' + FName); {$EndIf};
                     UTMzone := StrToInt(UTMzoneStr);
                     GeotiffCentroidLatLong(fName,Lat,Long);
                     if (Lat > 0) then LatHemi := 'N' else LatHemi := 'S';
                     {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('Shift setup done'); {$EndIf};
                     GDAL_Tools.ShiftAFile_UTM_WGS84_EGM2008(fName,SourceEGMName,VertEPSG,HorizEPSG,UTMzone,LatHemi);
                     if FileExists(SourceEGMName) then begin
                        {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('Datum shift success: ' + SourceEGMName); {$EndIf};
                     end
                     else begin
                        {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('Datum shift fail: ' + SourceEGMName); {$EndIf};
                        Result := false;
                     end;
                  end
                  else begin
                     {$IfDef RecordDEMIXDatumShift} HighLightInDebugFile('Country Datum Missing for: ' + FName); {$EndIf};
                     Result := false;
                  end;
                  {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('Datum shift out: ' + FName); {$EndIf};
              end;

     begin {function MergeTo10x10andPerformDatumShift}
          {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('MergeTo10x10andPerformDatumShift in, ' + AreaName + ' tiles=' + IntToStr(TilesInArea)); {$EndIf};
          Result := true;
          for i := 0 to pred(TilesInArea) do begin
             HeavyDutyProcessing := true;
             wmDEM.SetPanelText(0,TimeToStr(Now),true);
             if DEMIX_SpecialCaseRequiringMerge(AreaName) then begin
                OldTile := TheFiles.Strings[i];
                UTM_Tile := DEMIX_UTM_tileName(AreaName,MergesDirFName + OldTile);
                if (OldTile <> UTM_Tile) then begin
                    RenameFile(MergesDirFName + OldTile,MergesDirFName + UTM_Tile);
                    TheFiles.Strings[i] := UTM_Tile;
                end;
             end
             else UTM_Tile := DEMIX_UTM_tileName(AreaName,TheFiles.Strings[i]);

             wmDEM.SetPanelText(2,'Tile ' + IntToStr(succ(i)) + '/' + IntToStr(TilesInArea) + '  ' + UTM_Tile,true);
             TestDir := AreaDir + UTM_Tile + '\';
             SafeMakeDir(TestDir);
             SourceEGMName := WGS_EGMdir + UTM_Tile + '.tif';
             if FileExists(SourceEGMName) then begin
               {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('Datum shift already done: ' + UTM_Tile); {$EndIf};
             end
             else begin
                if DEMIX_SpecialCaseRequiringMerge(AreaName) then begin
                    {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('Special case merge for ' + AreaName); {$EndIf};
                    wmDEM.SetPanelText(3,'Merge for 10x10 km tile',true);
                    MergefName := MDtempDir + UTM_Tile + '.tif';
                    ThisTileFiles := tStringList.Create;
                    MergeDir := MergesDirFName + UTM_Tile;
                    Petmar.FindMatchingFiles(MergeDir,'*.tif',ThisTileFiles,2);
                    ProjName := '';
                    if (ThisTileFiles.Count = 0) then begin
                       {$IfDef RecordDEMIXDatumShift} WriteLineToDebugFile('No tiffs, check asc in ' + MergeDir); {$EndIf};
                       Petmar.FindMatchingFiles(MergeDir,'*.asc',ThisTileFiles,2);
                       {$If Defined(RecordMerge) or Defined(RecordTimeMerge) or Defined(MergeSummary)} WriteLineToDebugFile('Check ASC reprojection'); {$EndIf}
                       ProjName := FindSingleWKTinDirectory(SourceDir + 'merges\');
                       if (ProjName <> '') then ProjName := '-a_srs ' + ProjName;
                    end;
                    if (ThisTileFiles.Count = 0) then begin
                       {$IfDef RecordDEMIXDatumShift} HighLightInDebugFile('Could not find files to merge in ' + MergeDir); {$EndIf};
                    end
                    else begin
                        {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('Merging Tiles=' + IntToStr(ThisTileFiles.Count) + ' in ' + MergeDir); {$EndIf}
                        GDAL_Tools.UseGDAL_VRT_to_merge(MergefName,ThisTileFiles,ProjName);
                        if not FileExists(MergefName) then begin
                           //probably a Geotiff file read error in one of the the files
                           {$IfDef RecordDEMIXDatumShift} HighLightInDebugFile('Could not merge, files=' + IntToStr(ThisTileFiles.Count) + ' in ' + MergeFName + '  ' + UTM_Tile); {$EndIf};
                           Result := false;
                        end
                        else begin
                            {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('Created merge ' + MergeFName); {$EndIf};
                            if DatumShift(MergeFName) then begin
                               {$IfDef RecordDEMIXDatumShiftFull} WriteLineToDebugFile('Success, datum shift: ' + UTM_Tile); {$EndIf};
                            end
                            else begin
                               {$IfDef RecordDEMIXDatumShiftFull} WriteLineToDebugFile('Failure datum shift: ' + UTM_Tile); {$EndIf};
                               Result := false;
                            end;
                        end;
                    end
                end
                else begin
                    if DatumShift(TheFiles.strings[i]) then begin
                       {$IfDef RecordDEMIXDatumShiftFull} WriteLineToDebugFile('Single file Success, datum shift: ' + UTM_Tile); {$EndIf};
                    end
                    else begin
                       {$IfDef RecordDEMIXDatumShiftFull} WriteLineToDebugFile('Single file Failure, datum shift: ' + UTM_Tile); {$EndIf};
                       Result := false;
                    end;
                end;
                wmDEM.SetPanelText(3,'',true);

             end {for i};
          end;
         {$IfDef RecordDEMIXDatumShiftFull} WriteLineToDebugFile('MergeTo10x10andPerformDatumShift out, ' + AreaName); {$EndIf};
       end {procedure MergeTo10x10andPerformDatumShift};

var
   HRDEMDir : PathStr;
   Areas,TileSubDirs,TheFiles : tStringList;
   i,TilesInArea : integer;
   AreaName : shortstring;
begin {MakeSourceHRDEM_WGS84_EGM2008}
  {$IfDef RecordDEMIX} WriteLineToDebugFile('MakeSourceHRDEM_WGS84_EGM2008 in: '  + AvailPhysMemStr); {$EndIf};
  HeavyDutyProcessing := true;
  HRDEMDir := MDDef.DEMIX_BaseDir + 'aa_ref_HRDEM\';
  Areas := GetSubDirsInDirectory(HRDEMDir);
  for i := 0 to pred(Areas.Count) do begin
     AreaName := Areas.Strings[i];
     WGS_EGMdir := HRDEMDir + AreaName + '\wgs_egm\';
     SafeMakeDir(WGS_EGMdir);
     MergesDirFName := HRDEMDir + AreaName + '\merges\';
     SourceDir := HRDEMDir +  'aa_ref_HRDEM\' + AreaName + '\source\' ;
     if ValidPath(MergesDirFName) or ValidPath(SourceDir) then begin
        {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile(AreaName); {$EndIf};
        wmDEM.SetPanelText(1,IntToStr(succ(I)) + '/' + IntToStr(Areas.Count) + ' ' + AreaName,true);
        if DEMIX_SpecialCaseRequiringMerge(AreaName) then begin
            TileSubDirs := DEMIX_GetListOfAreas(MergesDirFName);
            TilesInArea := TileSubDirs.Count;
            {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('Merge required count=' + IntToStr(TilesInArea)); {$EndIf};
            if TilesInArea = 0 then Result := false
            else Result := MergeTo10x10andPerformDatumShift(AreaName,TilesInArea,TileSubDirs);
            TileSubDirs.Destroy;
        end
        else begin
           {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('No Merge required'); {$EndIf};
           theFiles := TstringList.Create;
           Petmar.FindMatchingFiles(SourceDir,'*.tif',TheFiles,1);
           TilesInArea := Thefiles.Count;
           if TilesInArea = 0 then Result := false
           else Result := MergeTo10x10andPerformDatumShift(AreaName,TilesInArea,TheFiles);
           TheFiles.Destroy;
        end;
     end;
  end;
  HeavyDutyProcessing := false;
  SetColorForWaiting;
  WMDEM.ClearStatusBarPanelText;

  {$IfDef TrackWGS84_EGM2008} WriteLineToDebugFile('MakeSourceHRDEM_WGS84_EGM2008 out: ' + AvailPhysMemStr); {$EndIf};
end {MakeSourceHRDEM_WGS84_EGM2008};



procedure Create15mFiles(StartDir : PathStr; AreaName : ShortString);
// Option = udCreate15m
const
   {$IfDef DEM15mShortCut}
      OpenMap = true;
   {$Else}
      OpenMap = false;
   {$EndIf}
var
   TheFiles : tStringList;
   LCName,CopName,ALOSname,FathomName,Ref15mName,DownFName,LocalFile,TileName,
   Area15mDir,TileDir,subName,HRDEMname,tname : PathStr;
   lc,i,SourceHRDEM,DEM15m,DEM : integer;
   Lat,Long : float64;
   TStr : shortstring;
   bbGeo,bbUTM : sfBoundBox;
   GridLimits : tGridLimits;

//{$Define RecordOverSample}
//{$Define IntermediateDEMs}
//{$Define TrackMissingData}
//{$Define TrackClipping}

   procedure GetOversampled(fName : PathStr; SeriesName : shortstring; NeedToTransformToEGM2008 : boolean = false);
   var
      DEM,Over : integer;
   begin
      DEM := LoadMapLibraryBox(true,bbGeo,SeriesName,OpenMap);
      if ValidDEM(DEM) then begin
         {$IfDef TrackMissingData} WriteLineToDebugFile('Over Load from library, missing data=' + IntToStr(DEMGlb[DEM].DEMheader.MissingValue)); {$EndIf}
         {$IfDef FullDEM15mDebug} DEMglb[SourcHRDEM].SaveAsGeotiff(TileDir + 'full_' + seriesName + '.tif'); {$EndIf}
         Over := DEMGlb[DEM15m].CloneAndOpenGridSetMissing(FloatingPointDEM,ExtractFileNameNoExt(fName),DEMGlb[DEM15m].DEMheader.ElevUnits);
         {$IfDef RecordOverSample} WriteLineToDebugFile(SeriesName + ' GDEM: ' + DEMGlb[DEM].DEM_size_km + DEMglb[DEM].DEMsizeMB + DEMGlb[DEM].DEM_bb_proj + DEMGlb[DEM].DEM_bb_geo); {$EndIf}
         {$IfDef RecordOverSample} WriteLineToDebugFile(SeriesName + ' Oversample: ' + DEMGlb[over].DEM_size_km + DEMglb[over].DEMsizeMB + DEMGlb[over].DEM_bb_proj + DEMGlb[over].DEM_bb_geo); {$EndIf}
         if ValidDEM(Over) then begin
            {$IfDef TrackMissingData} WriteLineToDebugFile('Over closed, missing data=' + IntToStr(DEMGlb[DEM].DEMheader.MissingValue)); {$EndIf}
            {$IfDef RecordOverSample} WriteLineToDebugFile(SeriesName + ' Oversample before holes: ' + DEMGlb[over].KeyParams); {$EndIf}
            DEMGlb[Over].FillHolesSelectedBoxFromReferenceDEM(DEM,hfEverything);
            {$IfDef RecordOverSample} WriteLineToDebugFile(SeriesName + ' Oversample after holes: ' + DEMGlb[over].KeyParams); {$EndIf}
            if NeedToTransformToEGM2008 then begin
               VerticalDatumShiftWithGDALtoEGM2008(Over,fName,false);
               //VerticalDatumShift(Over,vdEGM96toEGM2008);
            end
            else DEMglb[Over].SaveAsGeotiff(fName);
            CloseSingleDEM(Over);
         end;
         CloseSingleDEM(DEM);
         {$IfDef RecordOverSample} WriteLineToDebugFile('Oversampled ' + fName); {$EndIf}
      end;
   end;

   procedure ProcessTestDTM;
   begin
      {$IfDef RecordDEMIX15m} WriteLineToDebugFile('Getting DEM15m from map library, geo bb ' + sfBoundBoxToString(bbGeo)); {$EndIf}
      DEM15m := LoadMapLibraryBox(true,bbgeo,'GEM15_DTM',false);
      wmDEM.SetPanelText(0,TimeToStr(Now),true);
      if ValidDEM(DEM15m) then begin
         if DEMglb[DEM15m].DEMheader.UTMzone <> DEMglb[SourceHRDEM].DEMheader.UTMzone then begin
             CloseSingleDEM(DEM15m);
             {$IfDef RecordDEMIX15m} WriteLineToDebugFile('UTM zone mismatch, ' + IntToStr(DEMglb[DEM15m].DEMheader.UTMzone) + ' and ' + IntToStr(DEMglb[SourceHRDEM].DEMheader.UTMzone)); {$EndIf}
         end
         else begin
             {$IfDef TrackMissingData} WriteLineToDebugFile('DEM15 Load from library, missing data=' + IntToStr(DEMGlb[DEM15m].DEMheader.MissingValue)); {$EndIf}
             {$IfDef IntermediateDEMs} DEMglb[DEM15m].SaveAsGeotiff(TileDir + 'temp2_full_dem15.tif'); {$EndIf}
             {$If Defined(IntermediateDEMs) or Defined(TrackClipping)} WriteLineToDebugFile(DEMglb[DEM15m].AreaName + '   ' + DEMglb[DEM15m].KeyParams); {$EndIf}
             DEMglb[DEM15m].DEMheader.VerticalCSTypeGeoKey := VertCSEGM96;
             DEMGlb[DEM15m].UTMToDEMgridInteger(DEMGlb[SourceHRDEM].DEMBoundBoxUTM.xMin,DEMGlb[SourceHRDEM].DEMBoundBoxUTM.yMin,GridLimits.XGridLow,GridLimits.YGridLow);
             DEMGlb[DEM15m].UTMToDEMgridInteger(DEMGlb[SourceHRDEM].DEMBoundBoxUTM.xMax,DEMGlb[SourceHRDEM].DEMBoundBoxUTM.yMax,GridLimits.XGridHigh,GridLimits.YGridHigh);

             //DEMGlb[DEM15m].ProjToDEMGridInteger(DEMGlb[SourceHRDEM].DEMBoundBoxProj.xMin,DEMGlb[SourceHRDEM].DEMBoundBoxProj.yMin,GridLimits.XGridLow,GridLimits.YGridLow);
             //DEMGlb[DEM15m].ProjToDEMGridInteger(DEMGlb[SourceHRDEM].DEMBoundBoxProj.xMax,DEMGlb[SourceHRDEM].DEMBoundBoxProj.yMax,GridLimits.XGridHigh,GridLimits.YGridHigh);
             {$IfDef TrackClipping} WriteLineToDebugFile('DEM15 tile bb geo: ' + sfBoundBoxToString(DEMGlb[DEM15m].DEMBoundBoxGeo)); {$EndIf}
             {$IfDef TrackClipping} WriteLineToDebugFile('DEM15 tile bb proj: ' + sfBoundBoxToString(DEMGlb[DEM15m].DEMBoundBoxProj)); {$EndIf}
             {$IfDef TrackClipping} WriteLineToDebugFile('DEM15 tile bb UTM: ' + sfBoundBoxToString(DEMGlb[DEM15m].DEMBoundBoxUTM)); {$EndIf}
             {$IfDef TrackClipping} WriteLineToDebugFile('DEM15 tile bb grid: ' + GridLimitsToString(GridLimits)); {$EndIf}
             {$IfDef TrackClipping} WriteLineToDebugFile('DEM15 tile FullDEM bb grid: ' + GridLimitsToString(DEMGlb[DEM15m].FullDEMGridLimits)); {$EndIf}

             tName := NextFileNumber(MDtempDir, 'temp_dem15_','.tif');
             DEMGlb[DEM15m].SaveRectangleSubsetDEM(GridLimits,tName);
             {$IfDef IntermediateDEMs} Petmar.CopyFile(tName,TileDir + 'temp3_subset_dem15.tif'); {$EndIf}
             CloseSingleDEM(DEM15m);
             if FileExists(tName) then begin
                DEM15m := OpenNewDEM(tName,false,'DEM15m');
                {$IfDef TrackMissingData} WriteLineToDebugFile('DEM15 clipped, missing data=' + IntToStr(DEMGlb[DEM15m].DEMheader.MissingValue)); {$EndIf}
                {$IfDef IntermediateDEMs} WriteLineToDebugFile(DEMglb[DEM15m].AreaName + ' clipped  ' + DEMglb[DEM15m].KeyParams); {$EndIf}
                //VerticalDatumShift(DEM15m,vdEGM96toEGM2008);
                VerticalDatumShiftWithGDALtoEGM2008(DEM15m,subName,true);
                DEMglb[DEM15m].SaveAsGeotiff(SubName);
                {$IfDef TrackMissingData} WriteLineToDebugFile('DEM15 datum shift, missing data=' + IntToStr(DEMGlb[DEM15m].DEMheader.MissingValue)); {$EndIf}

                (*
                VerticalDatumShiftWithGDALtoEGM2008(DEM15m,subName);
                CloseSingleDEM(DEM15m);
                if FileExists(subName) then begin
                   DEM15m := OpenNewDEM(subName,false,'subname');
                   if ValidDEM(DEM15m) then begin
                      {$IfDef IntermediateDEMs} WriteLineToDebugFile(DEMglb[DEM15m].AreaName + ' EGM2008  ' + DEMglb[DEM15m].KeyParams); {$EndIf}
                   end;
                end
                else begin
                   {$IfDef RecordDEMIX} HighLightInDebugFile(TileName + ' Vert Datum Failure'); {$EndIf}
                end;
                *)
             end
             else begin
                {$IfDef RecordDEMIX} HighLightInDebugFile(TileName + ' Clipping Failure, desired grid limits ' + GridLimitsToString(GridLimits) ); {$EndIf}
             end;
          end;
      end
      else begin
         gem_15_TileName(false,bbgeo.ymax,bbgeo.xmax,DownFName,LocalFile);
         gem_15_TileName(false,bbgeo.ymax,bbgeo.xmin,DownFName,LocalFile);
         gem_15_TileName(false,bbgeo.ymin,bbgeo.xmax,DownFName,LocalFile);
         gem_15_TileName(false,bbgeo.ymin,bbgeo.xmin,DownFName,LocalFile);
         {$IfDef RecordDEMIX} HighLightInDebugFile('No valid DEM15 in map library but downloaded, ' + subName + DEMGlb[SourceHRDEM].DEM_bb_proj); {$EndIf}
      end;
   end {procedure ProcessTestDTM};


begin {procedure Create15mFiles}
   WGS_EGMdir := MDDef.DEMIX_BaseDir + 'aa_ref_HRDEM\' + AreaName + '\wgs_egm\';
   if ValidPath(WGS_EGMdir) then begin
      SafeMakeDir(StartDir);
      Area15mDir := StartDir + AreaName + '\';
      SafeMakeDir(Area15mDir);
      TheFiles := Nil;
      Petmar.FindMatchingFiles(WGS_EGMdir,'*.tif',TheFiles,1);
      TileDir := Area15mDir + HRDEMname + '\';
      RemoveNonMatchingFiles(TheFiles,'DTM');
      {$IfDef RecordDEMIX} WriteLineToDebugFile('Create15mFiles in for ' + AreaName + ' DTM tiles=' + IntToStr(TheFiles.Count)); {$EndIf}
      for i := 0 to pred(TheFiles.Count) do begin;
         wmDEM.SetPanelText(0,TimeToStr(Now),true);
         wmDEM.SetPanelText(2,'Tile ' + IntToStr(succ(i)) + '/' + IntToStr(TheFiles.Count),true);
         HRDEMname := TheFiles.Strings[i];
         TileName := ExtractFileNameNoExt(HRDEMname);
         TileDir := Area15mDir + TileName + '\';
         subName := TileDir + 'GEM15_' + IdentifyDEMIXtileAsDTMorDSM(TileName) + '.tif';

         CopName := TileDir + 'cop.tif';
         ALOSname := TileDir + 'alos.tif';
         FathomName := TileDir + 'fathom.tif';

         Ref15mName := TileDir + 'ref_' + IdentifyDEMIXtileAsDTMorDSM(TileName) + '.tif';
         LCName := TileDir + 'landcover.tif';

         if GeotiffExceedsOneUTMzone(HRDEMname) then begin
            GeotiffBoundingBoxGeo(HRDEMname, bbGeo);
            {$IfDef RecordDEMIX} HighLightInDebugFile(TileName + ' exceeds single UTM zone ' + sfBoundBoxToString(bbGeo,4)); {$EndIf}
            DeleteMultipleFiles(TileDir, '*.tif');
            if ValidPath(TileDir) then RmDir(TileDir);
         end
         else begin
            SafeMakeDir(TileDir);
            if FileExists(subName) and FileExists(CopName) and FileExists(ALOSname) and FileExists(FathomName) and FileExists(Ref15mName) and FileExists(LCName) then begin
               {$IfDef RecordDEMIX15AlreadyDone} WriteLineToDebugFile('Tile: ' + IntToStr(succ(i)) + '/' + IntToStr(TheFiles.Count) + '  ' + HRDEMname + ' is DTM,  All files present'); {$EndIf}
            end
            else begin
               {$IfDef RecordDEMIX15m} WriteLineToDebugFile('Tile: ' + IntToStr(succ(i)) + '/' + IntToStr(TheFiles.Count) + '  Processing required ' + ExtractFileNameNoExt(HRDEMname)); {$EndIf}
               SourceHRDEM := OpenNewDEM(HRDEMname,OpenMap,'source DEM');
               {$IfDef IntermediateDEMs} DEMglb[SourceHRDEM].SaveAsGeotiff(TileDir + 'temp1_source_hrdem.tif'); {$EndIf}

               {$IfDef RecordDEMIX15m} WriteLineToDebugFile('Source DEM: ' + DEMGlb[SourceHRDEM].DEM_size_km + DEMglb[SourceHRDEM].DEMsizeMB + DEMGlb[SourceHRDEM].DEM_bb_proj); {$EndIf}
               bbGeo := DEMglb[SourceHRDEM].DEMboundBoxGeo;
               bbUTM := DEMglb[SourceHRDEM].DEMboundBoxUTM;
               {$IfDef RecordDEMIX15m} WriteLineToDebugFile('Tile bounding box geo: ' + sfBoundBoxToString(bbGeo,4)); {$EndIf}

               if not FileExists(LCName) then begin
                  lc := LoadLC10LandCover(LCname,bbGeo,false,true);
                  if ValidDEM(lc) then begin
                     CloseSingleDEM(lc);
                  end
                  else begin
                     DEMglb[SourceHRDEM].DEMCenterPoint(Lat,Long);
                     TStr := 'Land cover not available for ' + AreaName + ' ' + LatLongDegreeToString(Lat,Long) + '  ' + GetLC10_fileName(Lat,Long);
                     {$IfDef RecordDEMIX} HighLightInDebugFile(TStr); {$EndIf};
                  end;
               end;

               if FileExists(subName) then begin
                  {$IfDef RecordDEMIX15mFull} WriteLineToDebugFile('DTM15m Exists, ' + subName); {$EndIf}
                  DEM15m := OpenNewDEM(subName,OpenMap);
                  {$IfDef RecordDEMIX15m} WriteLineToDebugFile('DTM15m Existing: ' + DEMGlb[DEM15m].DEM_size_km + DEMGlb[DEM15m].DEM_bb_proj + DEMGlb[DEM15m].DEM_bb_geo); {$EndIf}
               end
               else begin
                  ProcessTestDTM;
               end;
               if ValidDEM(DEM15m) then begin
                  if (not FileExists(Ref15mName)) then begin
                     DEM := MeanAggregateResampleDEM(false,SourceHRDEM,DEM15m,Ref15mName);
                     {$IfDef RecordDEMIX15m} WriteLineToDebugFile('Aggregated Ref15m: ' + DEMGlb[DEM].DEM_size_km + DEMglb[DEM].KeyParams); {$EndIf}
                  end;
                  if not FileExists(CopName) then GetOversampled(CopName,'COP30_HH');
                  if not FileExists(FathomName) then GetOversampled(FathomName,'FATHOMDEM');
                  if not FileExists(ALOSName) then GetOversampled(ALOSName,'AW3D30-FEB2025');
               end;
            end;
            CloseAllDEMs;
         end;
      end {for i};
      {$IfDef RecordDEMIX15m} WriteLineToDebugFile('Create15mFiles done for ' + AreaName + ' open DEMs=' + IntToStr(NumDEMsOpen)); {$EndIf}
   end
   else begin
      {$IfDef RecordDEMIX} HighLightinDebugFile('Create15mFiles WGS_EGM missing ' + WGS_EGMdir); {$EndIf}
   end;
end {procedure Create15mFiles};


procedure UTMbasedtilescreation(AreaName : shortstring);
// (Option = udCreateTiles
var
   TestDir,SourceEGMName,fName,TestName,LCname,RefName : PathStr;
   UTM_Tile,aDEM,TStr,DEMProgress : shortstring;
   TheFiles,TheDEMs,TileSubDirs : tStringList;
   SourceHRDEM,TestDEM,RefDEM,lc,TilesInArea : integer;
   Lat,Long : float64;
   bb : sfBoundBox;

   procedure MoveDEMstoSourceDir;
   //to make it easier to download data, it does not have to be manually put into SourceDir, just into the AreaDir
   //only works if the files are close to the 10x10 km target size for tiles
   var
      i,DEM : integer;
      fName : PathStr;
      TileSubDirs{,TheTiles} : tStringList;
   begin
      MessageToContinue('MoveDEMstoSourceDir disabled');
(*
       {$IfDef RecordDEMIX} WriteLineToDebugFile('Start MoveDEMstoSourceDir ' + AreaName); {$EndIf}
       TileSubDirs := DEMIX_GetListOfTileSubDirsInArea(MDDef.DEMIX_BaseDir,AreaName);
       if (TileSubDirs.Count = 0) then begin
          if not(ValidPath(SourceDir)) then begin
             {$IfDef RecordDEMIX} WriteLineToDebugFile('Start file movement for ' + AreaName); {$EndIf}
              //AreaDirectoryNames(AreaName,AreaDir,WGS_EGMdir,SourceDir,MergesDirFName);
              theFiles := TstringList.Create;
              Petmar.FindMatchingFiles(AreaDir,'*.tif',TheFiles,1);
              if (theFiles.Count > 0) then begin
                 SafeMakeDir(SourceDir);
                 for i := 0 to pred(TheFiles.Count) do begin
                    wmDEM.SetPanelText(2,IntToStr(succ(i)) + '/' + IntToStr(TheFiles.Count) + ' check size',true);
                    fName := theFiles.Strings[i];
                    if StrUtils.AnsiContainsText(fName,'(1).tif') then begin
                       DeleteFileIfExists(fName);
                    end
                    else begin
                       DEM := OpenNewDEM(fName,false);
                       if (not ValidDEM(DEM)) or (DEMglb[DEM].ComputeMissingDataPercentage(DEMglb[DEM].FullDEMGridLimits) > 25) then begin
                          DeleteFileIfExists(fName);
                       end
                       else begin
                          Petmar.MoveFile(fName,SourceDir + ExtractFileName(theFiles.Strings[i]));
                       end;
                       CloseSingleDEM(DEM);
                    end;
                 end;
              end;
              TheFiles.Destroy;
              TileSubDirs.Destroy;
           end;

           TheFiles := nil;
           Petmar.FindMatchingFiles(AreaDir + 'source\','*.tif',TheFiles,1);
           if (theFiles.Count = 0) then begin
              {$IfDef RecordDEMIX} WriteLineToDebugFile('UTMbasedtilescreation, No TIF files in ' + AreaDir + 'source\'); {$EndIf}
           end;
           TheFiles.Destroy;
       end
       else TileSubDirs.Destroy;
       {$IfDef RecordDEMIX} WriteLineToDebugFile('End MoveDEMstoSourceDir ' + AreaName); {$EndIf}
*)
   end;


   procedure MakeLandCoverGridForTile;
   var
      i : integer;
      TileSubDirs : tStringList;
   begin
       MessageToContinue('MakeLandCoverGridForTile disabled');
       (*
       TileSubDirs := DEMIX_GetListOfTileSubDirsInArea(AreaName);
       for i := 0 to pred(TileSubDirs.Count) do begin
          TestDir := MDDef.DEMIX_BaseDir + AreaName + '\' + TileSubDirs.Strings[i] + '\';
          LCname := TestDir + 'landcover.tif';
          if not FileExists(LCname) then begin
             wmDEM.SetPanelText(2,'Land cover ' + IntToStr(succ(i)) + '/' + IntToStr(TileSubDirs.Count),true);
             fName := TestDir + 'cop.tif';
             if FileExists(fName) then begin
                 wmDEM.SetPanelText(3,'Land cover ' + TileSubDirs.Strings[i],true);
                 LoadNewDEM(SourceHRDEM,fName,false);
                 if ValidDEM(SourceHRDEM) then begin
                     bb := DEMglb[SourceHRDEM].DEMBoundBoxGeo;
                     lc := LoadLC10LandCover(LCname,bb,false,true);
                     if ValidDEM(lc) then begin
                        CloseSingleDEM(lc);
                     end
                     else begin
                        DEMglb[SourceHRDEM].DEMCenterPoint(Lat,Long);
                        TStr := 'Land cover not available for ' + AreaName + ' ' + LatLongDegreeToString(Lat,Long) + '  ' + GetLC10_fileName(Lat,Long);
                        {$IfDef RecordDEMIX} HighLightInDebugFile(TStr); {$EndIf};

                     end;
                    {$IfDef RecordDEMIXFull} WriteLineToDebugFile('Finished land cover: ' + UTM_Tile); {$EndIf};
                 end;
             end
             else begin
                {$IfDef RecordDEMIXFull} WriteLineToDebugFile('COP DEM missing: ' + UTM_Tile); {$EndIf};
             end;
          end;
       end;
       TileSubDirs.Destroy;
       *)
   end {procedure MakeLandCoverGridForTile};


    procedure MakeTestAndReferenceDEMs;
    var
       i,j : integer;
       TileSubDirs : tStringList;
    begin
      MessageToContinue('MakeTestAndReferenceDEMs disabled');
(*
     if not FileExists(MapLibraryFName) then begin
        PickMapIndexLocation;
     end;
     if ValidPath(WGS_EGMdir) and FileExists(MapLibraryFName) then begin  //in case using second computer just to do hard part of work, like datum shift
         TileSubDirs := DEMIX_GetListOfPossibleAreas(AreaName);
         {$IfDef RecordDEMIXMakeTestEveryDEM} WriteLineToDebugFile('Start test/ref for ' + AreaName +  ' tiles=' + IntToStr(TileSubDirs.Count)); {$EndIf};
         for i := 0 to pred(TileSubDirs.Count) do begin
            {$IfDef RecordDEMIXMakeTestEveryDEM} WriteLineToDebugFile(TileSubDirs.Strings[i]); {$EndIf};
            UTM_Tile := DEMIX_TileNameFromSubDir(TileSubDirs.Strings[i]);
            TestDir := MDDef.DEMIX_BaseDir + AreaName + '\' + UTM_Tile + {RefTestStr +} '\';
            SafeMakeDir(TestDir);
            SourceHRDEM := 0;
            wmDEM.SetPanelText(2,IntToStr(succ(i)) + '/' + IntToStr(TileSubDirs.Count) + '  ' + UTM_Tile,true);
            SourceEGMName := WGS_EGMdir + UTM_tile + '.tif';
            if FileExists(SourceEGMName) then begin
                for j := 0 to pred(TheDEMs.Count) do begin
                   HeavyDutyProcessing := true;
                   aDEM := TheDEMs.strings[j];
                   {$IfDef RecordDEMIXMakeTestEveryDEM} WriteLineToDebugFile('Start test/ref for ' + aDEM); {$EndIf};
                   RefDEM := 0;
                   TestDEM := 0;
                   TestName := TestDir + aDEM + '.tif';
                   DEMProgress := IntToStr(succ(j)) + '/' + IntToStr(TheDEMs.Count);
                   if FileExists(TestName) then begin
                      LoadNewDEM(TestDEM,TestName,false);
                   end
                   else begin
                      {$If Defined(RecordDEMIXMakeTestEveryDEM) or Defined(RecordTestDEMmissing)} WriteLineToDebugFile('Need to make Test DEM for ' + aDEM + ' ' + TestName); {$EndIf};
                      wmDEM.SetPanelText(3,DEMProgress + ' Test DEM ' + aDEM,true);
                      MakeTestDEM(aDEM,TestDEM,SourceEGMName,TestName);
                   end;
                   MakeReferenceDEM(aDEM,TestDEM,RefDEM,SourceHRDEM,TestName,RefName,TestDir,SourceEGMName,DEMProgress);
                   CloseSingleDEM(TestDEM);
                   CloseSingleDEM(RefDEM);
                   {$IfDef RecordDEMIXFull} WriteLineToDebugFile('Done ' + aDEM + '  open DEMs=' + IntToStr(NumDEMsOpen) + '  open maps=' +  IntToStr(NumOpenMaps)); {$EndIf}
                end;
               {$IfDef RecordDEMIXFull} WriteLineToDebugFile('Finished DEMs ' + UTM_Tile); {$EndIf};
            end
            else begin
               {$IfDef RecordDEMIX} HighLightInDebugFile('Missing ' + SourceEGMName); {$EndIf};
            end;
         end;
      end
      else begin
         {$IfDef RecordDEMIXMakeTestEveryDEM} WriteLineToDebugFile('Fail test/ref for ' + AreaName +  ' tiles=' + IntToStr(TileSubDirs.Count)); {$EndIf};
      end;
      TileSubDirs.Destroy;
*)
    end {procedure MakeTestAndReferenceDEM};


begin {procedure UTMbasedtilescreation}
   MoveDEMstoSourceDir;
   {$If Defined(RecordDEMIX) or Defined(RecordDEMIXMemory)} WriteLineToDebugFile('UTMbasedtilescreation Start: ' + AreaName + '  ' +  AvailPhysMemStr); {$EndIf};
   NoDBPlots := true;
   theDEMs := GetListOfTestDEMsinUse;
   //AreaDirectoryNames(AreaName,AreaDir,WGS_EGMdir,SourceDir,MergesDirFName);

  // MakeSourceHRDEM_WGS84_EGM2008;
   MakeTestAndReferenceDEMs;

   MakeLandCoverGridForTile;
   CloseAllDEMs;
   wmDEM.ClearStatusBarPanelText;
   {$If Defined(RecordDEMIX) or Defined(RecordDEMIXMemory)} WriteLineToDebugFile('UTMbasedtilescreation Done ' + UTM_Tile + '  open DEMs=' + IntToStr(NumDEMsOpen) + '  open maps=' +  IntToStr(NumOpenMaps) + '  ' +  AvailPhysMemStr); {$EndIf};
end {procedure UTMbasedtilescreation};


procedure DEMIX_tile_statistics(Option : integer;AreaName : shortstring; StartingDir : PathStr);
//Option = udTileStats, udTileStats15m
const
   TileStatsString = 'AREA,DEMIX_TILE,COUNTRY,REF_DEM,LAT,LONG,AVG_ELEV,STD_ELEV,ELEV_RELF,AVG_SLOPE,STD_SLOPE,AVG_ROUGH,STD_ROUGH,RELIEF,FOREST_PC,URBAN_PC,BARREN_PC,WATER_PC,MIN_ELEV,MAX_ELEV,EDGE_FORST,EDGE_ALL';
var
   TileStats,TileList : tStringList;
   TileDir,TileStatsFName : PathStr;
   Country,DEMIX_tile : shortstring;
   RefDTM,LC, k       : integer;

         procedure GetTileStatistics(RefDEM,LandCoverGrid : integer);
         var
           ElevMomentVar,SlopeMomentVar,RoughMomentVar : tMomentVar;
           zs : ^bfarray32;
           Lat,Long : float64;
           aLine : shortstring;
           ForestPC,UrbanPC,BarrenPC,WaterPC : float32;
           Relief,Summit,BaseLevel,GeoRelief,Dropoff,Elev_Relf,ForestEdge,EdgeAll: float32;
         begin
            New(zs);
            ElevMomentVar := DEMGlb[RefDEM].ElevationMoments(DEMGlb[RefDEM].FullDEMGridLimits,msAll);
            {$IfDef TrackAverageStats} WriteLineToDebugFile('   elev  ' + ShortMomentResultsToString(ElevMomentVar));  {$EndIf}
            Relief := ElevMomentVar.Maxz - ElevMomentVar.Minz;
            if (Relief > 1) then begin
               SlopeMomentVar := DEMGlb[RefDEM].SlopeMoments(DEMGlb[RefDEM].FullDEMGridLimits,msAll);
               {$IfDef TrackAverageStats} WriteLineToDebugFile('   slope  ' + ShortMomentResultsToString(SlopeMomentVar));  {$EndIf}

               DEMGlb[RefDEM].RoughnessMomentsWithArray(DEMGlb[RefDEM].FullDEMGridLimits,RoughMomentVar,zs^);
               {$IfDef TrackAverageStats} WriteLineToDebugFile('   roughness  ' + ShortMomentResultsToString(RoughMomentVar));  {$EndIf}

               SimplifiedLandCoverPercentages(LandCoverGrid,DEMGlb[LandCoverGrid].FullDEMGridLimits,ForestPC,UrbanPC,BarrenPC,WaterPC);
               if (DEMGlb[LC].DEMHeader.ElevUnits = euWorldCover10m) then begin
                  ForestEdge := DEMGlb[LC].PercentageEdgePixels(10,EdgeAll);
               end
               else begin
                  ForestEdge := -999;
                  EdgeAll := -999;
               end;
               {$IfDef TrackAverageStats} WriteLineToDebugFile(AreaName + ' edges done');  {$EndIf}
               DEMGlb[RefDEM].QuickRelief(1,1,DEMGlb[RefDEM].FullDEMGridLimits,Relief,Summit,BaseLevel,GeoRelief,Dropoff,Elev_Relf);

               DEMGlb[RefDEM].DEMCenterPoint(Lat,Long);
               aline := AreaName + ',' + DEMIX_Tile + ',' + Country + ',' + IdentifyDEMIXtileAsDTMorDSM(DEMIX_Tile)  + ',' +
                  RealToString(Lat,-12,-3) + ',' + RealToString(Long,-12,-3) + ',' +
                  RealToString(ElevMomentVar.Mean,-12,-2) + ',' + RealToString(ElevMomentVar.Std_dev,-12,-2) + ',' + RealToString(Elev_Relf,-12,-2) + ',' +
                  RealToString(SlopeMomentVar.Mean,-12,-2)  + ',' + RealToString(SlopeMomentVar.Std_dev,-12,-2) + ',' +
                  RealToString(RoughMomentVar.Mean,-12,-2)  + ',' + RealToString(RoughMomentVar.Std_dev,-12,-2) + ',' +
                  RealToString(Relief,-12,-2) + ',' + RealToString(ForestPC,-12,-2)  + ',' + RealToString(UrbanPC,-12,-2) + ',' +
                  RealToString(BarrenPC,-12,-2) + ',' + RealToString(WaterPC,-12,-2)  + ','  + RealToString(ElevMomentVar.MinZ,-12,-2)  + ','  +
                  RealToString(ElevMomentVar.MaxZ,-12,-2) + ',' + RealToString(ForestEdge,-8,-2) + ',' + RealToString(EdgeAll,-8,-2);
               TileStats.Add(aLine);
               {$IfDef RecordDEMIX_TileStats} WriteLineToDebugFile(IntToStr(Pred(TileStats.Count)) + ' tiles after ' + DEMIX_Tile); {$EndIf}
            end
            else begin
               {$IfDef TrackAverageStats} WriteLineToDebugFile('Fail get statistics, low relief');  {$EndIf}
            end;
            Dispose(zs);
         end {procedure GetTileStatistics};

var
   fName,fName2: PathStr;
begin {procedure DEMIX_tile_statistics}
   if (AreaName[3] = '_') then Country := Copy(AreaName,1,2)
   else Country := 'US';
    {$IfDef RecordDEMIX} WriteLineToDebugFile('DEMIX_tile_statistics for ' + StartingDir + ' area=' + AreaName); {$EndIf}
    SafeMakeDir(StartingDir + 'aa_tile_stats\');
    TileStatsfName := StartingDir + 'aa_tile_stats\' + AreaName + '_tile_stats.csv';
    if FileExists(TileStatsfName) then begin
       {$IfDef RecordDEMIX_TileStats} WriteLineToDebugFile('Already exists ' + TileStatsfName); {$EndIf}
    end
    else begin
      TileStats := tStringList.Create;
      TileStats.Add(TileStatsString);

      TileList := DEMIX_GetListOfTileSubDirPathsInArea(StartingDir,AreaName);
      {$IfDef RecordDEMIX_TileStats} HighLightInDebugFile(AreaName + '  tiles=' + IntToStr(TileList.Count)); {$EndIf}

      for k := 0 to pred(TileList.count) do begin
         TileDir := StartingDir + AreaName + '\' + TileList.Strings[k] +'\';
         DEMIX_tile := UpperCase(ExtractFileNameNoExt(TileList.Strings[k]));
         {$IfDef RecordDEMIX_TileStats} WriteLineToDebugFile(IntToStr(succ(k)) + '/' + IntToStr(TileList.Count) + ' ' + DEMIX_tile); {$EndIf}
         wmDEM.SetPanelText(2,IntToStr(succ(k)) + '/' + IntToStr(TileList.Count) + ' ' + DEMIX_tile,true);
         fname := TileDir + 'landcover.tif';
          if (Option = udTileStats) then fname2 := TileDir + 'ref_' + IdentifyDEMIXtileAsDTMorDSM(DEMIX_Tile) + '_srtm.tif';
          if (Option = udTileStats15m) then fname2 := TileDir + 'ref_' + IdentifyDEMIXtileAsDTMorDSM(DEMIX_Tile) + '.tif';
          if FileExists(fName2) and FileExists(fName) then begin
             LC := OpenNewDEM(fName,false);
             RefDTM := OpenNewDEM(fName2,false);
             if ValidDEM(RefDTM) and ValidDEM(LC) then begin
                WaterMaskDEM(RefDTM,lc);
                GetTileStatistics(RefDTM,LC);
             end
             else begin
                {$IfDef RecordDEMIX_TileStats} WriteLineToDebugFile('Failure, RefDTM=' + IntToStr(RefDTM) + ' and LC=' + IntToStr(LC) + ' ' + DEMIX_tile); {$EndIf}
             end;
             CloseAllDEMs;
          end
          else begin
             {$IfDef RecordDEMIX} WriteLineToDebugFile(DEMIX_Tile + ' DEMIX_tile_statistics missing ref data'); {$EndIf}
          end;
       end;

       if (TileStats.count > 1) then begin
          TileStats.SaveToFile(TileStatsfName);
          {$IfDef RecordDEMIX_TileStats} WriteLineToDebugFile('Saved ' + TileStatsfName + ',' + ' n=' + IntToStr(pred(TileStats.count))); {$EndIf}
       end
       else begin
          {$IfDef RecordDEMIX} HighLightInDebugFile('No Summary stats for ' + TileStatsfName); {$EndIf}
       end;
       TileStats.Destroy;
       TileList.Destroy;
    end;
    wmDEM.ClearStatusBarPanelText;
end {procedure DEMIX_tile_statistics};


function StatsMode(Option : integer) : integer;
begin
   if Option in [udFUVCalc, udFUVpartials,udFUVcurves,udDiffDistribStat,udInterpolatedFUVs] then begin
     Statsmode := FUVoneSec;
   end
   else if Option in [udCreate15m,udInventory15m,udTileStats15m,udDiffDist15m,udFUV15m,udMergeMixedFUV15m,
                      udMergeDiffDist15m,udMergeTileStats15m,udInventoryCSV15m] then begin
     Statsmode := FUV15m;
   end
   else if (Option in [udClearAreaLocks]) then begin

   end
   else begin
     MessageToContinue('Incorrect option set in GetNamesForMode, ' + IntToStr(Option));
   end;
end;


procedure UTMbasedStats(StartDir : PathStr; Option : integer; AreaName : shortstring; DoAverageSlopeRefDTMs : tStringList = nil; DoAverageElevRefDTMs : tStringList = nil);
//Option in [udFUVCalc,udFUVpartials,udFUVcurves,udDiffDistribStat,udInterpolatedFUVs]
//Option in [udDiffDist15m]
const //for the 1 second GDEMs, which have multiple geometries
   Ref_SRTM = 1;
   Ref_ALOS = 2;
   Ref_CopHi = 3;
   Ref_ALOSHi = 4;
const  //for the 15 m which all have the same geometry
   Ref_DEM = 1;
const
   OpenMaps = false;
   MaxRefDEM = 4;
type
   tManyMomentVar = array[1..15] of tMomentVar;
var
   TileDir,ResultsFName,ResultsDir,fName,RefDEMName : PathStr;
   UTM_Tile,aDEM,aline,aline2,Criterion,Choice,DEMname : shortstring;
   TheDEMs,TheCriteria,FUVresults : tStringList;
   i,j,k,UseRef,LCGrid,TilesDB : integer;
   NPts,Fixed: int64;
   Lat,Long : float64;
   gl : tGridLimits;
   RefPresent,AllGridsPresent : boolean;
   RefLSPs,TestLSPs,RefDEMs,TestDEMs : array[1..10] of integer;
   Mean,Std : float32;

{$Define TrackFUV}
{$Define TrackFUVfull}
{$Define RecordUTMstats}

            procedure GetInterpolationComparisons;
            //Option in [udInterpolatedFUVs]
            const                 //   1         2          3          4          5           6           7            8           9          10         11       12
               ComparisonFields = ',COP_ALOS,  ALOS_COP,  COP_REF,  ALOS_REF,  COP_A_REF,  ALOS_C_REF,  REFA_REFC,  REFC_REFA,  D_REFC_A,  D_COP_ALOS, D_COP_2R, D_ALOS_2R';
            var
               TestCop,TestALOS,RefSRTM,RefALOS,
               Slope1,Slope2,SlopeR1,SlopeR2,T1,T2,TR1,TR2,R1,R2,RR1,RR2 : integer;


               procedure OneTileInterpolationComparisons(Param : shortstring; T1,T2,R1,R2 : integer);
               const
                  NumComp = 8;
                  Decs = 7;
               var
                  i : integer;
                  Fuv : array[1..NumComp] of float64;
                  mv : array[1..NumComp] of tMomentVar;
               begin
                    FUV[1] := GetFUVForPairGrids(DEMglb[T1].FullDEMGridLimits,T1,T2);
                    FUV[2] := GetFUVForPairGrids(DEMglb[T2].FullDEMGridLimits,T2,T1);
                    FUV[3] := GetFUVForPairGrids(DEMglb[T1].FullDEMGridLimits,T1,R1);
                    FUV[4] := GetFUVForPairGrids(DEMglb[T2].FullDEMGridLimits,T2,R2);
                    FUV[5] := GetFUVForPairGrids(DEMglb[T1].FullDEMGridLimits,T1,R2);
                    FUV[6] := GetFUVForPairGrids(DEMglb[T2].FullDEMGridLimits,T2,R1);
                    FUV[7] := GetFUVForPairGrids(DEMglb[R1].FullDEMGridLimits,R1,R2);
                    FUV[8] := GetFUVForPairGrids(DEMglb[R2].FullDEMGridLimits,R2,R1);

                    aline := UTM_Tile + ',' + AreaName + ',' + RealToString(Lat,-8,-2) + ',' + RealToString(Long,-8,-2) + ','  + Param + '_FUV';
                    for i := 1 to NumComp do begin
                       aline := aline + ',' + RealToString(FUV[i],-12,-Decs);
                    end;
                    aline := aline + ',' + RealToString(FUV[7]-FUV[8],-12,-Decs) +  ',' + RealToString(FUV[1]-FUV[2],-12,-Decs) +
                                     ',' + RealToString(FUV[3]-FUV[5],-12,-Decs) +  ',' + RealToString(FUV[4]-FUV[6],-12,-Decs);
                    fuvResults.Add(aLine);

                    mv[1] := GridDifferenceStatsTwoGrids(DEMglb[T1].FullDEMGridLimits,T1,T2);
                    mv[2] := GridDifferenceStatsTwoGrids(DEMglb[T2].FullDEMGridLimits,T2,T1);
                    mv[3] := GridDifferenceStatsTwoGrids(DEMglb[T1].FullDEMGridLimits,T1,R1);
                    mv[4] := GridDifferenceStatsTwoGrids(DEMglb[T2].FullDEMGridLimits,T2,R2);
                    mv[5] := GridDifferenceStatsTwoGrids(DEMglb[T1].FullDEMGridLimits,T1,R2);
                    mv[6] := GridDifferenceStatsTwoGrids(DEMglb[T2].FullDEMGridLimits,T2,R1);
                    mv[7] := GridDifferenceStatsTwoGrids(DEMglb[R1].FullDEMGridLimits,R1,R2);
                    mv[8] := GridDifferenceStatsTwoGrids(DEMglb[R2].FullDEMGridLimits,R2,R1);

                    aline := UTM_Tile + ',' + AreaName + ',' + RealToString(Lat,-8,-2) + ',' + RealToString(Long,-8,-2) + ','  + Param + '_MAE';
                    for i := 1 to NumComp do begin
                       aline := aline + ',' + RealToString(mv[i].MAE,-12,-Decs);
                    end;
                    aline := aline + ',' + RealToString(mv[7].MAE-mv[8].MAE,-12,-Decs) +  ',' + RealToString(mv[1].MAE-mv[2].MAE,-12,-Decs) +
                                     ',' + RealToString(mv[3].MAE-mv[5].MAE,-12,-Decs) +  ',' + RealToString(mv[4].MAE-mv[6].MAE,-12,-Decs);
                    fuvResults.Add(aLine);

                    aline := UTM_Tile + ',' + AreaName + ',' + RealToString(Lat,-8,-2) + ',' + RealToString(Long,-8,-2) + ','  + Param + '_RMSE';
                    for i := 1 to NumComp do begin
                       aline := aline + ',' + RealToString(mv[i].RMSE,-12,-Decs);
                    end;
                    aline := aline + ',' + RealToString(mv[7].RMSE-mv[8].RMSE,-12,-Decs) +  ',' + RealToString(mv[1].RMSE-mv[2].RMSE,-12,-Decs) +
                                     ',' + RealToString(mv[3].RMSE-mv[5].RMSE,-12,-Decs) +  ',' + RealToString(mv[4].RMSE-mv[6].RMSE,-12,-Decs);
                    fuvResults.Add(aLine);

                    aline := UTM_Tile + ',' + AreaName + ',' + RealToString(Lat,-8,-2) + ',' + RealToString(Long,-8,-2) + ','  + Param + '_LE90';
                    for i := 1 to NumComp do begin
                       aline := aline + ',' + RealToString(mv[i].LE90,-12,-Decs);
                    end;
                    aline := aline + ',' + RealToString(mv[7].LE90-mv[8].LE90,-12,-Decs) +  ',' + RealToString(mv[1].LE90-mv[2].LE90,-12,-Decs) +
                                     ',' + RealToString(mv[3].LE90-mv[5].LE90,-12,-Decs) +  ',' + RealToString(mv[4].LE90-mv[6].LE90,-12,-Decs);
                    fuvResults.Add(aLine);
               end;

            begin {procedure GetInterpolationComparisons}
                if (FUVresults = nil) then begin
                   fuvResults := tStringList.Create;
                   aline := aline + ComparisonFields;
                   fuvResults.Add(aLine);
                end;
                TestCop := TestDEMs[1];
                TestALOS := TestDEMs[2];
                RefSRTM := RefDEMs[Ref_SRTM];
                RefALOS := RefDEMs[Ref_ALOS];
                if ValidDEM(Ref_SRTM) and ValidDEM(RefALOS) and ValidDEM(TestCop) and ValidDEM(TestALOS) then begin
                    //do not consider high latitude DEMs
                    //second grid in pair is linearly interpolated to match first
                    OneTileInterpolationComparisons('ELEV',TestDEMs[1],TestDEMs[2],RefDEMs[Ref_SRTM],RefDEMs[Ref_ALOS]);

                    Slope1 := CreateSlopeMap(TestCop,false);
                    Slope2 := CreateSlopeMap(TestAlos,false);
                    SlopeR1 := CreateSlopeMap(RefSRTM,false);
                    SlopeR2 := CreateSlopeMap(RefALOS,false);
                    OneTileInterpolationComparisons('Slope',Slope1,Slope2,SlopeR1,SlopeR2);

                    R1 := CreateRoughnessSlopeStandardDeviationMap(False,TestCop,MDDef.DEM_ruff_window);
                    R2 := CreateRoughnessSlopeStandardDeviationMap(False,TestALOS,MDDef.DEM_ruff_window);
                    RR1 := CreateRoughnessSlopeStandardDeviationMap(False,RefSRTM,MDDef.DEM_ruff_window);
                    RR2 := CreateRoughnessSlopeStandardDeviationMap(False,RefALOS,MDDef.DEM_ruff_window);
                    OneTileInterpolationComparisons('RUFF',R1,R2,RR1,RR2);

                    //T1 := WBT_TangentialCurvature(false,DEMGlb[TestCop].GeotiffDEMName);
                    //T2 := WBT_TangentialCurvature(false,DEMGlb[TestALOS].GeotiffDEMName);
                    //TR1 := WBT_TangentialCurvature(false,DEMGlb[RefSRTM].GeotiffDEMName);
                    //TR2 := WBT_TangentialCurvature(false,DEMGlb[RefALOS].GeotiffDEMName);
                    OneTileInterpolationComparisons('TANGC',T1,T2,TR1,TR2);
                end;
            end {procedure GetInterpolationComparisons};


        procedure GetNamesForMode(StartDir : PathStr; Option : integer; AreaName : shortstring; var ResultsDir,ResultsfName : PathStr);
        begin
           ResultsDir := '';
           ResultsfName := '';
           case Option of
              udFUVCalc,udFUV15m :    ResultsDir := StartDir + 'aa_fuv_results\';
              udInterpolatedFUVs : ResultsDir := StartDir + 'aa_interpolated_fuv_results\';
           end;
           case Option of
              udFUVCalc,udFUV15m :    ResultsfName := ResultsDir + AreaName + '_fuv_results.csv';
              udDiffDistribStat,udDiffDist15m : ResultsfName := ResultsDir + AreaName + '_diff_dist.csv';
              udInterpolatedFUVs : ResultsfName := ResultsDir + AreaName + '_interpolated_fuv.csv';
           end;
        end;


       procedure LoadAndMaskDEMs;
       var
          j : integer;
          RefType : shortstring;
       begin
           RefType := IdentifyDEMIXtileAsDTMorDSM(UTM_Tile);
           LCgrid := OpenOneDEM(TileDir,'landcover');
           {$IfDef TrackMissingData} WriteLineToDebugFile('LoadAndMaskDEMs in, missing data=' + IntToStr(DEMGLb[lcGrid].DEMheader.MissingValue)); {$EndIf}

           DEMGLb[lcGrid].MarkInRangeMissing(80,80,Fixed,false);
           if (StatsMode(Option) = FUV15m) then begin
              RefDEMs[Ref_DEM] := OpenOneDEM(TileDir,RefDEMName,LCGrid);
           end
           else begin
              RefDEMs[Ref_SRTM] := OpenOneDEM(TileDir,'ref_' + RefType + '_srtm',LCGrid);
              RefDEMs[Ref_ALOS] := OpenOneDEM(TileDir,'ref_' + RefType + '_alos',LCGrid);
              RefDEMs[Ref_CopHi] := OpenOneDEM(TileDir,'ref_' + RefType + '_cop',LCGrid);    //for high latitudes where x spacing changes
              RefDEMs[Ref_ALOSHi] := OpenOneDEM(TileDir,'ref_' + RefType + '_alos1',LCGrid);  //for high latitudes where x spacing changes
           end;

          wmDEM.SetPanelText(3,'Open DEMs',true);

          for j := 1 to theDEMs.Count do begin
             aDEM := theDEMs.Strings[pred(j)];
             TestDEMs[j] := OpenOneDEM(TileDir,aDEM,LCGrid);
             {$IfDef TrackVerticalDatum} if ValidDEM(TestDEMs[j]) then WriteLineToDebugFile('FUV open ' + aDEM + ' vdatum=' + IntToStr(DEMglb[TestDEMs[j]].DEMheader.VerticalCSTypeGeoKey)); {$EndIf}
          end;
          DEMglb[RefDEMs[1]].DEMCenterPoint(Lat,Long);
        end;


         procedure ExpandLSPcalcFName(var fName : PathStr);
         begin
           fName := StringReplace(fName,'cos-a','cos_aspect',[rfReplaceAll, rfIgnoreCase]);
           fName := StringReplace(fName,'sin-a','sin_aspect',[rfReplaceAll, rfIgnoreCase]);
           fName := StringReplace(fName,'sin-sc','sin_sc',[rfReplaceAll, rfIgnoreCase]);
         end;


             function GetRefDEM(DEM : integer) : integer;
             var
                xspace : float64;
                DEMname : shortstring;
             begin
                if ValidDEM(DEM) then begin
                    if StatsMode(Option) = FUV15m then begin
                       Result := Ref_DEM;
                    end
                    else begin
                       xSpace := DEMGlb[DEM].DEMHeader.DEMxSpacing * 3600;
                       DEMname := Uppercase(DEMGlb[DEM].AreaName);
                       if (DEMname = 'COP') then begin
                          if (xSpace > 1.01) then Result := Ref_CopHi else Result := Ref_SRTM;
                       end
                       else if (DEMname = 'ALOS') then begin
                          if (xSpace > 1.01) then Result := Ref_ALOSHi else Result := Ref_ALOS;
                       end
                       else if (DEMname = 'GEDTMV1_2') or (DEMname = 'EDTM') or (DEMname = 'FATHOM') or (DEMname = 'FABDEM') then Result := Ref_SRTM
                       else MessageToContinue('Need to define reference DTM in code for ' + DEMGlb[DEM].AreaName);
                    end;
                    {$If Defined(RecordRefDTM)} if Not ValidDEM then HighlightInDebugFile('DEM: ' + DEMGlb[DEM].AreaName + ' missing reference'); {$EndIf}

                    {$If Defined(RecordRefDTMFull)} WriteLineToDebugFile('DEM: ' + DEMGlb[DEM].AreaName + '  reference: ' + DEMGlb[Result].AreaName); {$EndIf}
                end
                else Result := 0;
             end;

            procedure GetDifferenceDistributionStatistics;
            //Option in [udDiffDistribStat]
            var
               xoffset,yoffset : integer;
               zs : ^bfarray32;
               SameGrid : boolean;

               procedure DoOneDiffDist(which : shortstring);

                     procedure ProcessOne(Criterion : shortstring; MomentVar : tManyMomentVar);
                     var
                        Decimals : integer;

                            procedure DoOneLine(Param : shortstring);
                            var
                               k : integer;
                               aLine : shortstring;
                            begin
                                aline := UTM_Tile + ',' + AreaName + ',' + RealToString(Lat,-8,-2) + ',' + RealToString(Long,-8,-2) + ',' + Criterion +
                                   GISdb[TilesDB].MyData.GetFieldByNameAsString('REF_DEM') + ',' + CommonTileStats(TilesDB) + ',' + Param;
                                for k := 1 to theDEMs.Count do begin
                                    if Param = '_MEAN' then aline := aline + ',' + RealToString(MomentVar[k].Mean,-12,-Decimals);
                                    if Param = '_MED' then  aline := aline + ',' + RealToString(MomentVar[k].Median,-12,-Decimals);
                                    if Param = '_RMSE' then aline := aline + ',' + RealToString(MomentVar[k].RMSE,-12,-Decimals);
                                    if Param = '_LE90' then aline := aline + ',' + RealToString(MomentVar[k].LE90,-12,-Decimals);
                                    if Param = '_MAE' then  aline := aline + ',' + RealToString(MomentVar[k].MAE,-12,-Decimals);
                                    if Param = '_AVD' then aline := aline + ',' + RealToString(MomentVar[k].avg_dev,-12,-Decimals);
                                    if Param = '_STD' then aline := aline + ',' + RealToString(MomentVar[k].std_dev,-12,-Decimals);
                                    //this should use the std dev of the reference, which is not easily found here
                                    //if Param = '_NMAE' then aline := aline + ',' + RealToString(MomentVar[k].MAE / MomentVar[k].std_dev,-12,-Decimals);
                                end;
                                fuvResults.Add(aLine);
                            end;

                     begin {procedure ProcessOne}
                        if (Criterion = 'TAND') then Decimals := 8 else Decimals := 3;
                        DoOneLine('_MEAN');
                        DoOneLine('_MED');
                        DoOneLine('_RMSE');
                        DoOneLine('_LE90');
                        DoOneLine('_MAE');
                        DoOneLine('_AVD');
                        DoOneLine('_STD');
                        //DoOneLine('_NMAE');
                     end {procedure ProcessOne};

               var
                  Col,Row,K : integer;
                  z,zref : float32;
                  MomentVar : tManyMomentVar;
                begin {procedure DoOneDiffDist}
                    wmDEM.SetPanelText(3,Which,true);
                    for k := 1 to theDEMs.Count do begin
                       if ValidDEM(TestDEMs[k]) then begin
                          InitializeMomentVar(MomentVar[k]);
                          if (StatsMode(Option) = FUV15m) then begin
                             UseRef := Ref_DEM;
                          end
                          else begin
                             UseRef := RefDEMs[GetRefDEM(TestDEMs[k])];
                          end;
                          if ValidDEM(UseRef) then begin
                             SameGrid := DEMGlb[UseRef].SecondGridJustOffset(TestDEMs[k],xoffset,yoffset);
                             for Col := 0 to pred(DEMglb[UseRef].DEMheader.NumCol) do begin
                                for Row := 0 to pred(DEMglb[UseRef].DEMheader.NumRow) do begin
                                   if (Which = 'ELVD') or (Which = 'SLPD') then begin
                                      if DEMGlb[UseRef].GetElevMetersOnGrid(col,row,zref) and DEMGlb[TestDEMs[k]].GetElevMetersOnGrid(Col+xoffset,Row+yoffset,z) then begin
                                         inc(MomentVar[k].NPts);
                                         zs^[MomentVar[k].NPts] := z-zref;
                                      end;
                                   end
                                   else if (Which = 'RUFD') then begin
                                      if DEMGlb[UseRef].RoughnessFromSlopeSTD(Col,Row,5,zref) and DEMGlb[TestDEMs[k]].RoughnessFromSlopeSTD(Col+xoffset,Row+yoffset,5,z) then begin
                                         inc(MomentVar[k].NPts);
                                         zs^[MomentVar[k].NPts] := z-zref;
                                      end;
                                   end;
                                end;
                             end;
                             moment(zs^,MomentVar[k],msIncludeLE90);
                          end
                          else begin
                             MessageToContinue('Invalid reference DEM in DoOneDiffDist');
                          end;
                       end;
                    end;
                    ProcessOne(Which,MomentVar);
               end {procedure DoOneDiffDist};

            begin {procedure DoOneDiffDist}
               New(zs);
                if DEMIX_NoVerticalShift(AreaName) then begin
                   //not valid becasue unable to shift reference to EGM2008
                end
                else begin
                   DoOneDiffDist('ELVD');
                end;
                DoOneDiffDist('SLPD');
                //DoOneDiffDist('RUFD');
                //DoOneDiffDist('TAND');
                Dispose(zs);
            end {procedure DoOneDiffDist};


       procedure GetFUVStatistics;
          label
             MissingData;
          var
             Crit,k : integer;
             LSPvalue : float64;
             DEMname : shortstring;
             {$IfDef DEMIXtrackFUV} IsNANproblem : boolean; {$EndIf}
          begin
             {$IfDef TrackFUV} WriteLineToDebugFile('GetFUVStatistics ' +  AreaName + '  ' + UTM_Tile); {$EndIf}
             HeavyDutyProcessing := true;
             for Crit := 0 to pred(theCriteria.Count) do begin
                Criterion := theCriteria.Strings[Crit];
                if DEMIX_NoVerticalShift(AreaName) and ((Criterion = 'ELEV') or (Criterion = 'Z_FIT')) then begin
                   //skip this one, since we have mismatch with reference vertical datum
                end
                else begin
                    wmDEM.SetPanelText(3,IntToStr(succ(Crit)) + '/' + IntToStr(TheCriteria.Count) + '  ' + Criterion,true);
                    aline := UTM_Tile + ',' + AreaName + ',' + RealToString(Lat,-8,-2) + ',' + RealToString(Long,-8,-2) + ',' + Criterion +  ',' +
                                   GISdb[TilesDB].MyData.GetFieldByNameAsString('REF_DEM') + ',' + CommonTileStats(TilesDB);
                    if (Criterion <> 'ELEV') then begin
                       if Option in [udFUVPartials,udFUVCurves] then begin
                          for k := 1 to MaxRefDEM do begin
                            if ValidDEM(RefDEMs[k]) then begin
                               fName := MDtempDir + DEMglb[RefDEMs[k]].AreaName + '_' + Criterion + '.tif';
                               ExpandLSPcalcFName(fName);
                               if not FileExists(fName) then begin
                                  {$If Defined(RecordFUVcreateFull)} then WriteLineToDebugFile('#####  RecordFUVcreateFull missing ' + fName); {$EndIf}
                                  RefLSPs[k] := OpenNewDEM(fName,false);
                               end;
                            end;
                          end;
                       end
                       else begin
                          for k := 1 to MaxRefDEM do begin
                             if ValidDEM(RefDEMs[k]) then begin
                                RefLSPs[k] := CreateSingleLSPGrid(OpenMaps,RefDEMs[k],Criterion);
                                {$IfDef DEMIXtrackFUV}
                                   WriteLineToDebugFile(DEMglb[RefDEMs[k]].AreaName + ' missing=' + RealToString(DEMGlb[RefDEMs[k]].ComputeMissingDataPercentage(DEMGlb[RefDEMs[k]].FullDEMGridLimits),-12,-2) + '%');
                                   WriteLineToDebugFile(DEMglb[RefLSPs[k]].AreaName + ' missing=' + RealToString(DEMGlb[RefLSPs[k]].ComputeMissingDataPercentage(DEMGlb[RefLSPs[k]].FullDEMGridLimits),-12,-2) + '%');
                                {$EndIf}
                             end;
                          end;
                          {$If Defined(RecordFUVcreateFull)} if not FileExists(fName) then WriteLineToDebugFile('Reference criteria created for ' + Criterion); {$EndIf}
                       end;
                    end;

                    for k := 1 to theDEMs.Count do begin
                      {$IfDef DEMIXtrackFUV} IsNANproblem := false; {$EndIf}
                       DEMname := TheDEMs.Strings[pred(k)];
                       if ValidDEM(TestDEMs[k]) then begin
                           UseRef := GetRefDEM(TestDEMs[k]);
                           if (Criterion = 'ELEV') or ValidDEM(RefLSPs[UseRef]) then begin
                               {$If Defined(RecordFUVcreateFull)} WriteLineToDebugFile('Start ' + DEMGlb[TestDEMs[k]].AreaName + '  Ref=' + DEMGlb[TestDEMs[UseRef]].AreaName); {$EndIf}
                               gl := DEMglb[RefDEMs[UseRef]].FullDEMGridLimits;
                               if (Criterion = 'ELEV') then begin
                                  aline := aLine + ',' + RealToString(GetFUVForPairGrids(gl,RefDEMs[UseRef],TestDEMs[k]),-12,8);
                               end
                               else begin
                                  if Option in [udFUVpartials,udFUVCurves] then begin
                                    fName := MDtempDir + DEMglb[TestDEMs[k]].AreaName + '_' + Criterion + '.tif';
                                    ExpandLSPcalcFName(fName);
                                    TestLSPs[k] := OpenNewDEM(fName,false);
                                  end
                                  else begin
                                     MDdef.ShowWinExec := false;
                                     TestLSPs[k] := CreateSingleLSPGrid(OpenMaps,TestDEMs[k],Criterion);
                                  end;
                                  if ValidDEM(TestLSPs[k]) then begin
                                      LSPvalue := GetFUVForPairGrids(gl,RefLSPs[UseRef],TestLSPs[k]);
                                      aline := aLine + ',' + RealToString(LSPvalue,-12,8);
                                  end
                                  else begin
                                     aline := aLine + ',-9999';
                                  end;
                               end;
                           end
                           else begin
                               HighLightInDebugFile('##### Missing ref dem=' + IntToStr(UseRef) + '  criterion = ' + Criterion);
                           end;
                       end
                       else begin
                          aline := aLine + ',-9999';
                       end;
                    end;
                    fuvResults.Add(aLine);
                end;
                MissingData:;
             end {for j};
             CloseAllDEMs;
          end {procedure GetFUVStatistics};


begin {procedure UTMbasedStats}
   HeavyDutyProcessing := true;
   wmDEM.SetPanelText(1,AreaProgress,true);
   if (Option in [udPixelGeometrySlope,udAverageTileElevations]) then begin
      TheCriteria := Nil;
   end
   else begin
       DEMIX_CriteriaToleranceFNameFromMode(Option);
       GetNamesForMode(StartDir,Option,AreaName,ResultsDir,ResultsfName);
       SafeMakeDir(ResultsDir);
       if FileExists(ResultsFName) then begin
          {$IfDef RecordUTMstatsFull} WriteLineToDebugFile(ResultsfName + ' exists'); {$EndIf};
          exit;
       end;
       TheCriteria := GetListDEMIXOrderedCriteria(DEMIX_criteria_tolerance_fName);
   end;

   fName := StartDir + 'aa_tile_stats\' + AreaName + '_tile_stats.dbf';
   if not FileExists(fName) then fName := ChangeFileExt(fName,'.csv');

   OpenNumberedGISDataBase(TilesDB,fName);
   if not ValidDB(TilesDB) then begin
      {$IfDef RecordDemix} HighLightInDebugFile('Tile stats missing: ' + fName); {$EndIf};
      exit;
   end;

   if (Option in [udInterpolatedFUVs,udDiffDist15m,udFUV15m]) then begin
      theDEMs := tStringList.Create;
      theDEMs.Add('COP');
      theDEMs.Add('ALOS');
      theDEMs.Add('FATHOM');
      theDEMs.Add('GEM15_DTM');
      theDEMs.Add('GEM15_DSM');
   end
   else begin
      theDEMs := GetListOfTestDEMsinUse;
   end;

   {$If Defined(RecordUTMstats) or Defined(TrackFUV)} WriteLineToDebugFile(AreaProgress + ' Start UTMbasedStats,' + ' option=' + IntToStr(Option) + ' tiles=' + IntToStr(GISdb[TilesDB].MyData.FiltRecsInDB) +  ' test DEMs=' + IntToStr(theDEMs.Count)); {$EndIf};

   fuvResults := nil;
   //for i := 0 to pred(TileList.Count) do begin
   i := 0;
   while not GISdb[TilesDB].MyData.eof do begin
      UTM_Tile := GISdb[TilesDB].MyData.GetFieldByNameAsString('DEMIX_TILE');
      inc(i);
      wmDEM.SetPanelText(0,TimeToStr(Now),true);
      wmDEM.SetPanelText(1,AreaProgress,true);
      wmDEM.SetPanelText(2,IntToStr(i) + '/' + IntToStr(GISdb[TilesDB].MyData.FiltRecsInDB) + '  ' + UTM_tile,true);
      TileDir := StartDir + AreaName + '\' +  UTM_Tile + '\';
      for j := 1 to 5 do RefDEMs[j] := 0;
      for j := 1 to 10 do TestDEMs[j] := 0;

      AllGridsPresent := true;
      if true then begin //AllGridsPresent then begin
         if (StatsMode(Option) = FUV15m) then begin
            RefDEMname := 'ref_' + IdentifyDEMIXtileAsDTMorDSM(UTM_Tile);
            RefPresent := FileExists(TileDir + RefDEMName + '.tif');
         end
         else begin
            RefPresent := (FileExists(TileDir + 'ref_dtm_srtm' + '.tif') or FileExists(TileDir + 'ref_dsm_srtm' + '.tif')) and FileExists(TileDir + 'ref_dtm_alos' + '.tif');
         end;
         if RefPresent then begin
             LoadAndMaskDEMs;
             if (Option in [udPixelGeometrySlope,udAverageTileElevations]) then begin
                  wmDEM.SetPanelText(3,'Average tile slope',true);
                  aline := UTM_Tile + ',' + AreaName + ',' + RealToString(Lat,-8,-2) + ',' + RealToString(Long,-8,-2);
                  aline2 := UTM_Tile + ',' + AreaName + ',' + RealToString(Lat,-8,-2) + ',' + RealToString(Long,-8,-2);
                  for j := 1 to 5 do begin
                     if ValidDEM(RefDEMs[j]) then begin
                        aline := aline + ',' + RealToString(DEMglb[RefDEMs[j]].AverageDEMslope(DEMglb[RefDEMs[j]].FullDEMGridLimits),-8,-2);
                        DEMglb[RefDEMs[j]].ElevationStatistics(DEMglb[RefDEMs[j]].FullDEMGridLimits,Mean,Std,NPts);
                        aline2 := aline2 + ',' + RealToString(Mean,-8,-2);
                     end
                     else begin
                        aline := aline + ',-9999';
                        aline2 := aline2 + ',-9999';
                     end;
                  end;
                  for j := 1 to theDEMs.Count do begin
                      DEMName := theDEMs.Strings[pred(j)];
                      aline := aline + ',' + RealToString(DEMglb[TestDEMs[j]].AverageDEMslope(DEMglb[TestDEMs[j]].FullDEMGridLimits),-8,-2);
                      DEMglb[TestDEMs[j]].ElevationStatistics(DEMglb[TestDEMs[j]].FullDEMGridLimits,Mean,Std,NPts);
                      aline2 := aline2 + ',' + RealToString(Mean,-8,-2);
                  end;
                  DoAverageSlopeRefDTMs.Add(aline);
                  DoAverageElevRefDTMs.Add(aline2);
             end
             else begin
                if Option in [udInterpolatedFUVs] then begin
                   GetInterpolationComparisons;
                end
                else begin
                    if (FUVresults = nil) then begin
                       aLine := 'DEMIX_TILE,AREA,LAT,LONG,CRITERION,REF_DEM,' + CommonTileStatsNames(TilesDB);
                       fuvResults := tStringList.Create;
                       for j := 1 to theDEMs.Count do aline := aLine + ',' + theDEMs.Strings[pred(j)];
                       fuvResults.Add(aLine);
                    end;
                    if Option in [udDiffDistribStat,udDiffDist15m] then begin
                       GetDifferenceDistributionStatistics;
                    end
                    else if Option in [udFUVCalc,udFUV15m] then begin
                       GetFUVStatistics;
                    end;
                end;
             end;
         end
         else begin
            {$IfDef RecordUTMstats} WriteLineToDebugFile('##### Ref Files missing'); {$EndIf};
         end;
      end
      else begin
         {$IfDef RecordUTMstats} WriteLineToDebugFile('##### DEM Files missing'); {$EndIf};
      end;

      CloseAllDEMs;
      CleanUpTempDirectory(false);
      wmDEM.SetPanelText(2,'',true);
      wmDEM.SetPanelText(3,'',true);
      GISdb[TilesDB].MyData.Next;
   end {for i};
   if (fuvResults <> Nil) then begin
      if (fuvResults.Count > 1) then begin
         fuvResults.SaveToFile(ResultsfName);
      end
      else begin
         {$IfDef RecordUTMstats} HighLightInDebugFile('No Results for ' + ResultsfName); {$EndIf};
      end;
   end;
   //TileList.Destroy;
   theDEMs.Destroy;
   CloseSingleDB(TilesDB);
   WMDEM.ClearStatusBarPanelText;
end {procedure UTMbasedStats};


   procedure DEMIX_UTM_AreaTileSurvey(theAreas : tStringList);
   //Option = udCSVReportByArea
   //April 2026 commented out partials and curvatures, not expected to be used going forward
   var
      j,db : integer;
      theDEMs,Report,TileSubDirs : tStringList;
      fName,StartDir : PathStr;
      CSVthere,StatsThere,DiffDistThere,HRDEMThere,GDEMThere,
      aLine1,aline2,AreaName : shortstring;
   begin
   MessageToContinue('DEMIX_UTM_AreaTileSurvey disabled');
(*
      Report := tStringList.Create;
      theDEMs := GetListOfTestDEMsinUse;
      StartDir := MDDef.DEMIX_BaseDir;
      aline1 := 'Area,TILES,FUV_CSV,' + {PART_CSV,CURVE_CSV, +} 'STATS_CSV,DIFF_DIST,HRDEM_COMP,GDEM_COMP';
      Report.Add( aline1);
      StartProgress('File Status');
      for j := 0 to pred(theAreas.Count) do  begin
         if (j mod 10 = 0) then UpdateProgressBar(j/theAreas.Count);
         AreaName := theAreas.Strings[j];
         TileSubDirs := DEMIX_GetListOfTileSubDirsInArea(StartDir,AreaName);
         AreaProgress := IntToStr(succ(j)) + '/' + IntToStr(theAreas.Count) + '  ' + AreaName;
         AreaDirectoryNames(AreaName,AreaDir,WGS_EGMdir,SourceDir,MergesDirFName);
          wmDEM.SetPanelText(1,AreaProgress,true);
           if FileExists(StartDir + 'aa_fuv_results\' + AreaName + '_fuv_results.csv') then CSVthere := 'Yes' else CSVthere := 'NO';
           //if FileExists(StartDir + 'aa_partials_results\' + AreaName + '_fuv_partials.csv') then PartThere := 'Yes' else PartThere := 'NO';
           //if FileExists(StartDir + 'aa_curvatures_results\' + AreaName + '_fuv_curvatures.csv') then CurveThere := 'Yes' else CurveThere := 'NO';
           if FileExists(StartDir + 'aa_tile_stats\' + AreaName + '_tile_stats.csv') then StatsThere := 'Yes' else StatsThere := 'NO';
           if FileExists(StartDir + 'aa_diff_dist_results\' + AreaName + '_diff_dist.csv') then DiffDistThere := 'Yes' else DiffDistThere := 'NO';
           if FileExists(StartDir + 'aa_hrdem_compare_dsm_dtm\' + AreaName + '_compare_dsm_dtm.csv') then HRDEMThere := 'Yes' else HRDEMThere := 'NO';
           if FileExists(StartDir + 'aa_gdem_compare_dsm_dtm\' + AreaName + '_gdem_dsm_dtm.csv') then GDEMThere := 'Yes' else GDEMThere := 'NO';
           aLine2 := AreaName + ',' + IntToStr(TileSubDirs.Count) + ',' + CSVthere + ',' + {PartThere + ',' + CurveThere + ',' +} StatsThere + ',' +
              DiffDistThere + ',' + HRDEMthere + ',' + GDEMthere;
           Report.Add(aline2);
           TileSubDirs.Destroy;
       end;
       fName := NextFileNumber(MDtempDir,LastSubDir(StartDir) + '_area_tile_survey','.dbf');
       db := PetDBUtils.StringList2CSVtoDB(Report,fName);
       GISdb[db].ClearGISfilter;
       theDEMs.Destroy;
       EndProgress;
*)
    end {procedure DEMIX_UTM_AreaTileSurvey};


procedure DEMIX_SourceFileSurvey(StartDir : PathStr; theAreas : tStringList);
// Option = udSourceFileSurvey
var
   Report,TileList,MergeList : tStringList;
   aLine,AreaName,TileName,UTM_Tile : ShortString;
   i,j,k,DEM : integer;
   MP : float64;
   fName : PathStr;
begin
   Report := tStringList.Create;
   Report.Add('AREA,DEMIX_TILE,SIZE_MB,MERGED,FILE_NAME');
   TileList := nil;
   for i := 0 to pred(theAreas.count) do begin
      AreaName := theAreas.Strings[i];
      wmDEM.SetPanelText(1,IntToStr(succ(i)) + '/' + IntToStr(TheAreas.Count) + '  ' + AreaName,true);
      if DEMIX_SpecialCaseRequiringMerge(AreaName) then begin
         TileList := DEMIX_GetListOfTileNamesInArea(StartDir,AreaName);
         for j := 0 to pred(TileList.count) do begin
            SourceDir := MergesDirFName + TileList.Strings[j] + '\';
            Petmar.FindMatchingFiles(SourceDir,'*.tif',MergeList,1);
            if (MergeList.Count = 0) then Petmar.FindMatchingFiles(SourceDir,'*.asc',MergeList,1);
            if (MergeList.Count = 0) then begin
              {$IfDef RecordDEMIX} WriteLineToDebugFile('No HRDEM in ' + SourceDir); {$EndIf};
            end
            else begin
                for k := 0 to pred(MergeList.count) do begin
                   TileName := MergeList.Strings[k];
                   DEM := Petmar.GetFileSize(TileName);
                   MP := DEM / 1024 / 1024;
                   aline := AreaName + ',' + TileList.Strings[j] + ',' + RealToString(MP,-8,-2) + ',' + IntToStr(MergeList.Count) + ',' + ExtractFileName(TileName);
                   Report.Add(Aline);
                end;
            end;
         end;
      end
      else begin
          SourceDir := MDDef.DEMIX_BaseDir + AreaName + '\source\';
          Petmar.FindMatchingFiles(SourceDir,'*.tif',TileList,1);
          for j := 0 to pred(TileList.count) do begin
             TileName := TileList.Strings[j];
             UTM_Tile := DEMIX_UTM_tileName(AreaName,TileName);
             DEM := Petmar.GetFileSize(TileName);
             MP := DEM / 1024 / 1024;
             aline := AreaName + ',' + UTM_Tile + ',' + RealToString(MP,-8,-2) + ',1,' + ExtractFileName(TileName);
             Report.Add(Aline);
          end;
      end;
   end;
   fName := MDTempDir + 'HRDEM_source_files.dbf';
   PetDBUtils.StringList2CSVtoDB(Report,fName);
end {procedure DEMIX_FileFill};


procedure DEMIX_FileFill(StartDir : PathStr; theAreas : tStringList; DEMtoUse : shortstring = 'ref_dtm_srtm.tif');
// Option = udFileFillReport
var
   Report,TileList : tStringList;
   aLine,AreaName,TileName,TStr : ShortString;
   i,j,DEM,LC : integer;
   Fixed : int64;
   MP,Missing,Missing2,Lat,Long : float64;
   fName,fName2 : PathStr;
begin
   Report := tStringList.Create;
   Report.Add('AREA,DEMIX_TILE,TILE_SIZE,LAT,LONG,MEGA_PIXELS,PC_FULL,PC_DRY,PTS_USED,PROBLEMS');
   for i := 0 to pred(theAreas.count) do begin
      AreaName := theAreas.Strings[i];
      wmDEM.SetPanelText(1,IntToStr(succ(i)) + '/' + IntToStr(TheAreas.Count) + '  ' + AreaName,true);
      TileList := DEMIX_GetListOfTileNamesInArea(StartDir,AreaName);
      for j := 0 to pred(TileList.count) do begin
         TileName := TileList.Strings[j];
         aline := AreaName + ',' + TileName + ',';
         wmDEM.SetPanelText(2,IntToStr(succ(j)) + '/' + IntToStr(TileList.Count) + '  ' + TileName,true);
         fName := MDDef.DEMIX_BaseDir + AreaName + '\' + TileList.Strings[j] + '\' + DEMtoUse;
         fName2 := MDDef.DEMIX_BaseDir + AreaName + '\' + TileList.Strings[j] + '\landcover.tif';
         if FileExists(fName) and FileExists(fName2) then begin
            DEM := OpenNewDEM(fName,false);
            LC := OpenNewDEM(fName2,false);
            MP := (DEMGLb[DEM].DEMHeader.NumCol * DEMGLb[DEM].DEMHeader.NumRow) / 1024;
            Missing := DEMglb[DEM].ComputeMissingDataPercentage(DEMGlb[DEM].FullDEMGridLimits);
            DEMGLb[lc].MarkInRangeMissing(80-0.001,80+0.001,Fixed,false);
            MaskGridFromSecondGrid(DEM,lc,msSecondMissing);
            Missing2 := DEMglb[DEM].ComputeMissingDataPercentage(DEMGlb[DEM].FullDEMGridLimits);
            DEMglb[DEM].DEMCenterPoint(Lat,Long);
            aline := aline + DEMGlb[DEM].DEM_size_km + ',' + RealToString(Lat,-12,-3) + ',' + RealToString(Long,-12,-3) + ',' + RealToString(MP,-8,-4) + ',' + RealToString(100-Missing,-8,-2)  +
                ',' + RealToString(100-Missing2,-8,-2) + ',' + RealToString(0.01 * (100-Missing2)*MP,-8,-2)+  ',  ';
            CloseSingleDEM(DEM);
            CloseSingleDEM(LC);
         end
         else begin
            if FileExists(fName) then TStr := 'Landcover'
            else if FileExists(fName2) then TStr := 'Ref SRTM'
            else TStr := 'Ref SRTM and landcover';
            Aline := aline + '0,0,0,0,' + TStr + ' missing';
         end;
         Report.Add(Aline);
      end;
   end;
   fName := MDTempDir + 'tile_voids.dbf';
   PetDBUtils.StringList2CSVtoDB(Report,fName);
end {procedure DEMIX_FileFill};


procedure DEMIX_Tile_BoundingBox(StartDir : PathStr; theAreas : tStringList; DEMtoUse : shortstring = 'ref_dtm_srtm.tif');
// Option = udTileBoundingBoxes
var
   Report,TileList : tStringList;
   aLine,AreaName,TileName : ShortString;
   i,j : integer;
   fName : PathStr;
   bb : sfBoundBox;
begin
   Report := tStringList.Create;
   Report.Add('AREA,DEMIX_TILE,Lat_LOW,Long_Low,Lat_Hi,Long_Hi');
   for i := 0 to pred(theAreas.count) do begin
      AreaName := theAreas.Strings[i];
      wmDEM.SetPanelText(1,IntToStr(succ(i)) + '/' + IntToStr(TheAreas.Count) + '  ' + AreaName,true);
      TileList := DEMIX_GetListOfTileNamesInArea(StartDir,AreaName);
      for j := 0 to pred(TileList.count) do begin
         TileName := TileList.Strings[j];
         fName := MDDef.DEMIX_BaseDir + AreaName + '\' + TileList.Strings[j] + '\' + DEMtoUse;
         if FileExists(fName) then begin
            if GeotiffBoundingBoxGeo(fName,bb) then begin
               aline := AreaName + ',' + TileName + ',' + RealToString(bb.ymin,-12,-6) + ',' + RealToString(bb.xmin,-12,-6) + ',' +
                  RealToString(bb.ymax,-12,-6) + ',' + RealToString(bb.xmax,-12,-6);
               Report.Add(Aline);
            end;
         end;
      end;
   end;
   fName := MDTempDir + 'tile_bounding_boxes.dbf';
   PetDBUtils.StringList2CSVtoDB(Report,fName);
end {procedure DEMIX_FileFill};


procedure DEMIX_CompareLandcovers(StartDir : PathStr; theAreas : tStringList; DEMtoUse : shortstring = 'ref_dtm_srtm.tif');
// Option = udCompareLandCover
var
   Report,TileList : tStringList;
   aLine,AreaName,TileName : ShortString;
   i,j,DEM,LC : integer;
   Lat,Long : float64;
   fName,fName2 : PathStr;
   ForestPC,UrbanPC,BarrenPC,WaterPC : float32;
begin
   Report := tStringList.Create;
   Report.Add('AREA,DEMIX_TILE,LAT,LONG,FOREST_10,BARREN_10,URBAN_10,FOREST_100,BARREN_100,URBAN_100');
   for i := 0 to pred(theAreas.count) do begin
      AreaName := theAreas.Strings[i];
      wmDEM.SetPanelText(1,IntToStr(succ(i)) + '/' + IntToStr(TheAreas.Count) + '  ' + AreaName,true);
      TileList := DEMIX_GetListOfTileSubdirPathsInArea(StartDir,AreaName);
      for j := 0 to pred(TileList.count) do begin
         TileName := TileList.Strings[j];
         aline := AreaName + ',' + TileName + ',';
         wmDEM.SetPanelText(2,IntToStr(succ(j)) + '/' + IntToStr(TileList.Count) + '  ' + TileName,true);
         fName := MDDef.DEMIX_BaseDir + AreaName + '\' + TileList.Strings[j] + '\' + DEMtoUse;
         fName2 := MDDef.DEMIX_BaseDir + AreaName + '\' + TileList.Strings[j] + '\landcover.tif';
         if FileExists(fName) and FileExists(fName2) then begin
            DEM := OpenNewDEM(fName,false);
            DEMglb[DEM].DEMCenterPoint(Lat,Long);
            LC := OpenNewDEM(fName2,false);
            SimplifiedLandCoverPercentages(LC,DEMGlb[LC].FullDEMGridLimits,ForestPC,UrbanPC,BarrenPC,WaterPC);
            CloseSingleDEM(LC);
            aline := aline + RealToString(Lat,-12,-3) + ',' + RealToString(Long,-12,-3) + ',' + RealToString(ForestPC,-8,-2) + ',' + RealToString(BarrenPC,-8,-2)  +
                ',' + RealToString(UrbanPC,-8,-2) + ',';
            LC := LoadLC100LandCover('',DEMglb[DEM].DEMBoundBoxGeo,false);
            SimplifiedLandCoverPercentages(LC,DEMGlb[LC].FullDEMGridLimits,ForestPC,UrbanPC,BarrenPC,WaterPC);
            CloseSingleDEM(LC);
            aline := aline + RealToString(ForestPC,-8,-2) + ',' + RealToString(BarrenPC,-8,-2)  + ',' + RealToString(UrbanPC,-8,-2);
            CloseSingleDEM(DEM);
         end;
         Report.Add(Aline);
      end;
   end;
   fName := MDTempDir + 'compare_landcover.dbf';
   PetDBUtils.StringList2CSVtoDB(Report,fName);
end {procedure DEMIX_FileFill};


procedure DEMIX_SelectivelyDeleteCSVresults(theAreas : tStringList);
//Option = udDeleteResultsCSVsForAreas

        procedure DeleteCSV_FilesforArea(AreaName : shortstring);
        begin
            DeleteFileIfExists(MDDef.DEMIX_BaseDir + 'aa_fuv_results\' + AreaName + '_fuv_results.csv');
            DeleteFileIfExists(MDDef.DEMIX_BaseDir + 'aa_partials_results\' + AreaName + '_fuv_partials.csv');
            DeleteFileIfExists(MDDef.DEMIX_BaseDir + 'aa_curvatures_results\' + AreaName + '_fuv_curvatures.csv');
            DeleteFileIfExists(MDDef.DEMIX_BaseDir + 'aa_diff_dist_results\' + AreaName + '_diff_dist.csv');
            DeleteFileIfExists(MDDef.DEMIX_BaseDir + 'aa_tile_stats\' + AreaName + '_tile_stats.csv');
        end;

var
   i : integer;
   AreaName : PathStr;
begin
   for i := 0 to pred(theAreas.count) do begin
      AreaName := theAreas.Strings[i];
      DeleteCSV_FilesForArea(AreaName);
   end;
end;


procedure TakeCareOfInvalidTiles(theAreas : tStringList);
//Option in [udInvalidTiles]
const
   FixIssues = false;
var
   //i,j,k,
   i,j,DEM,TestDEM,EGMref,lc : integer;
   AreaName,aLine : shortstring;
   SourceEGMName,{fName,}TileDirName{,AreaLock} : PathStr;
   //theDEMs, Findings,TileDirs : tStringList;
   Lat1,Long1,Lat2,Long2,DistanceMeters,Bearing: float64;
   bb : sfBoundBox;
   //HaveSRTMref,HaveALOSref,
   OneBad : boolean;


       function CheckCentroidDistance(BaseDEM : integer; TestName : shortstring) : boolean;
       var
          fName : PathStr;
          TestDEM : integer;
       begin
           Result := true;
           TestName := UpperCase(TestName);
           fName := TileDirName + TestName + '.tif';
           if GeotiffCentroidLatLong(fName,Lat2,Long2) then begin
               VincentyCalculateDistanceBearing(Lat1,Long1,Lat2,Long2,DistanceMeters,Bearing);
               if (DistanceMeters > 5000) then begin
                  aLine := aline + ',' + RealToString(0.001 * DistanceMeters,-12,-2);
                  OneBad := true;
                  Result := false;
                  if (TestName = 'ALOS') then begin
                     LoadNewDEM(DEM,fName,false);
                     DEMGlb[DEM].SaveGridSubsetGeotiff(fName,DEMGlb[DEM].sfBoundBox2tGridLimits(bb));
                     CloseSingleDEM(TestDEM);
                     aLine := aLine + ' (subset)';
                  end;
               end
               else aLine := aline + ',OK' ;
           end
           else begin
              aLine := aLine + ',' + 'Missing';
              OneBad := true;
              if FixIssues and ((TestName = 'EDTM') or (TestName = 'GEDTMV0') or  (TestName = 'GEDTMV1_1') or  (TestName = 'GEDTM1_2')) then begin
                 wmDEM.SetPanelText(3,'DownLoad',true);
                 TestDEM := WebExtractGEDTMorEDTM(TestName,bb,fName,false);
                 if ValidDEM(TestDEM) then
                    aLine := aLine + ' (added)'
                 else Result := false;
                 CloseSingleDEM(TestDEM);
              end
              else if (TestName = 'LANDCOVER') then begin
                 if FixIssues then begin
                     wmDEM.SetPanelText(3,'DownLoad',true);
                     lc := LoadLC10LandCover(fName,bb,false,true);
                     if ValidDEM(lc) then
                        aLine := aLine + ' (added)'
                     else Result := false;
                 CloseSingleDEM(lc);
                 end;
              end
              else if (TestName = 'REF_DTM_GEDTM') or (TestName = 'REF_DTM_SRTM') or (TestName = 'REF_DTM_ALOS') then begin
                 Result := false;
                 //handle later, with one loading of SourceEGM
              end
              else begin
                 //does not yet handle the test DEMs loaded from the library
                 //MakeTestDEM(aDEM,SourceHRDEM,TestDEM,SourceEGMName,TestName);
              end;
           end;
           wmDEM.SetPanelText(3,'',true);
       end;


            procedure MakeOneRef(aDEM : shortstring);
            var
               TestName,RefName : PathStr;
               RefDEM : integer;
            begin
               TestName := TileDirName + aDEM + '.tif';
               if FileExists(TestName) then begin
                  LoadNewDEM(TestDEM,TestName,false);
                  RefDEM := 0;
                  MakeReferenceDEM(aDEM,TestDEM,RefDEM,EGMRef,TestName,RefName,TileDirName,SourceEGMName);
               end
               else WriteLineToDebugFile('Missing, cannot create ref:  ' + TestName);
               CloseSingleDEM(TestDEM);
               CloseSingleDEM(RefDEM);
           end;


var
   Paths,theTiles : tStringList;
   OldName,NewName,MergeDir : PathStr;
   TileName : shortstring;
   CountryName : shortstring;
begin {procedure TakeCareOfInvalidTiles}
     Paths := tStringList.Create;
     Paths.Add(MDdef.DEMIX_BaseDir);
     if GetMultipleDirectories('Areas to process',Paths) then begin

        for i := 0 to pred(Paths.Count) do begin
           AreaName := UpperCase(LastSubDir(Paths.Strings[i]));
           CountryName := UpperCase(Copy(AreaName,1,2));
           theTiles := GetSubDirsInDirectory(Paths.Strings[i]);
           for j := 0 to pred(theTiles.Count) do begin
               TileName := LastSubDir(TheTiles.Strings[j]) + '\';
               if ANSIcontainsText(TileName,AreaName) then begin
                  OldName := Paths[i] + TileName;
                  TileName := StringReplace(TileName,AreaName,CountryName,[rfReplaceAll, rfIgnoreCase]);
                  NewName := Paths[i] + TileName;
                  RenameFile(OldName,NewName);
               end;
           end;

           MergeDir := Paths.Strings[i] + 'merges\';
           if ValidPath(MergeDir) then begin
               theTiles := GetSubDirsInDirectory(MergeDir);
               for j := 0 to pred(theTiles.Count) do begin
                   TileName := LastSubDir(TheTiles.Strings[j]) + '\';
                   if ANSIcontainsText(TileName,AreaName) then begin
                      OldName := MergeDir + TileName;
                      TileName := StringReplace(TileName,AreaName,CountryName,[rfReplaceAll, rfIgnoreCase]);
                      NewName := MergeDir + TileName;
                      RenameFile(OldName,NewName);
                   end;
               end;
           end;

           MergeDir := Paths.Strings[i] + 'wgs_egm\';
           if ValidPath(MergeDir) then begin
               FindMatchingFiles(MergeDir,'*.tif',TheTiles,1);
               for j := 0 to pred(theTiles.Count) do begin
                   TileName := ExtractFileName(theTiles.Strings[j]);
                   if ANSIcontainsText(TileName,AreaName) then begin
                      OldName := MergeDir + TileName;
                      TileName := StringReplace(TileName,AreaName,CountryName,[rfReplaceAll, rfIgnoreCase]);
                      NewName := MergeDir + TileName;
                      RenameFile(OldName,NewName);
                   end;
               end;
           end;


        end;
     end;
     Paths.Destroy;


(*
   WriteLineToDebugFile('Identify problem data sets and start fixing, areas=' + IntToStr(theAreas.Count));
   theDEMs := GetListOfTestDEMsinUse;
   Findings := tStringList.Create;
   aLine := 'AREA,DEMIX_TILE,SOURCE_EGM,SRTM_REF,ALOS_REF,LANDCOVER';
   for i := 0 to pred(theDEMs.Count) do begin
       aline := aline + ',' + theDEMs.Strings[i];
   end;
   Findings.Add(aLine + ',' + 'EVERYTHING');
   for i := 0 to pred(theAreas.Count) do begin
      AreaName := theAreas.Strings[i];
      AreaLock := MDDef.DEMIX_BaseDir + AreaName + '\aa_arealocked.txt' ;
      if ClonedEXE and FileExists(AreaLock) then begin
         WriteLineToDebugFile('Area locked: ' + AreaName);
      end
      else begin
        theAreas.SaveToFile(AreaLock);
        WGS_EGMdir := MDDef.DEMIX_BaseDir + AreaName + '\wgs_egm\';
        wmDEM.SetPanelText(1,IntToStr(i) + '/' + IntToStr(theAreas.Count) + '  ' + AreaName,true);
        if DEMIX_SpecialCaseRequiringMerge(AreaName) then begin
           WriteLineToDebugFile('Not yet doing special areas: ' + AreaName);
        end
        else begin
          TileDirs := DEMIX_GetListOfTileNamesInArea(AreaName);
          WriteLineToDebugFile('Start: ' + AreaName + '   tiles=' + IntToStr(TileDirs.Count));
          for j := 0 to pred(TileDirs.Count) do begin
             wmDEM.SetPanelText(2,IntToStr(j) + '/' + IntToStr(TileDirs.Count) + '  ' + TileDirs.Strings[j],true);
             OneBad := false;
             aLine := AreaName + ',' + TileDirs.Strings[j];
             SourceEGMName := WGS_EGMdir + TileDirs.Strings[j] + '.tif';
             if FileExists(SourceEGMName) then aline := aline + ',OK'
             else begin
                aLine := aline + ',missing';
                OneBad := true;
             end;

             TileDirName := MDDef.DEMIX_BaseDir + AreaName + '\' + TileDirs.Strings[j] + RefTestStr +'\';
             if ValidPath(TileDirName) and FileExists(SourceEGMName) then begin
               GeotiffCentroidLatLong(SourceEGMName,Lat1,Long1);
               GeotiffBoundingBoxGeo(SourceEGMName,bb);
               HaveSRTMref := CheckCentroidDistance(DEM,'ref_dtm_srtm');
               HaveALOSref := CheckCentroidDistance(DEM,'ref_dtm_alos');
               CheckCentroidDistance(DEM,'landcover');
               for k := 0 to pred(theDEMs.Count) do begin
                  CheckCentroidDistance(DEM,theDEMs.Strings[k]);
               end;
             end;

             if FixIssues and FileExists(SourceEGMName) then begin
                if (not HaveSRTMref) or (not HaveALOSref) then begin
                   if FileExists(SourceEGMName) then begin
                       LoadNewDEM(EGMref,SourceEGMName,false);
                       if (not HaveSRTMref) then begin
                           MakeOneRef('FATHOM');
                           MakeOneRef('COP');  //makes high latitude version
                       end;
                       if (not HaveALOSref) then MakeOneRef('ALOS');
                       CloseSingleDEM(EGMref);
                   end
                   else WriteLineToDebugFile('Missing, cannot create all refs:  ' + SourceEGMName);
                end;
             end;
             if OneBad then Findings.Add(aLine + ',PROBLEM')
             else Findings.Add(aLine + ',OK');
          end {for j};
         end {OK for special area};
         DeleteFileIfExists(AreaLock);
      end {OK for area lock};
   end {for i};
   if (Findings.Count > 1) then begin
      fName := MDTempDir + 'tile_location_inventory.dbf';
      PetDBUtils.StringList2CSVtoDB(Findings,fName);
   end
   else MessageToContinue('No problems encountered');
   DeleteFileIfExists(AreaLock);
*)

(*

   WriteLineToDebugFile('Fix alos file sizes');
   Done := 0;
   for i := 0 to pred(theAreas.Count) do begin
      AreaName := theAreas.Strings[i];
      wmDEM.SetPanelText(1,IntToStr(i) + '/' + IntToStr(theAreas.Count) + '  ' + AreaName,true);
      TileDirs := DEMIX_GetListOfTileNamesInArea(AreaName);
      for j := 0 to pred(TileDirs.Count) do begin
         TileDirName := MDDef.DEMIX_BaseDir + AreaName + '\' + TileDirs.Strings[j] + RefTestStr +'\';
         fName := TileDirName + 'alos.tif';
         if (Petmar.GetFileSize(fName) > 2000000) or (Petmar.GetFileSize(fName) < 10000) then begin
            inc(done);
            WriteLineToDebugFile(IntToStr(Done) + '  ' + fName + '   ' + SmartMemorySizeBytes(Petmar.GetFileSize(fName)));
            fName2 := TileDirName + 'cop.tif';
            if FileExists(fName2) then begin
                LoadNewDEM(COP,fName2,false);
                bb := DEMglb[COP].DEMBoundBoxGeo;
                CloseSingleDEM(Cop);
                if (Petmar.GetFileSize(fName) > 2000000) then begin
                    LoadNewDEM(ALOS,fName,false);
                    if not ValidDEM(ALOS) then begin
                       WriteLineToDebugFile('Point 1, ALOS still bad');
                    end;
                    DEMGlb[ALOS].SaveGridSubsetGeotiff(fName,DEMGlb[ALOS].sfBoundBox2tGridLimits(bb));
                    WriteLineToDebugFile('Subset ' + fName + '   ' + SmartMemorySizeBytes(Petmar.GetFileSize(fName)));
                    CloseSingleDEM(ALOS);
                end;
                if (Petmar.GetFileSize(fName) < 10000) then begin
                   ALOS := LoadMapLibraryBox(true,bb,'AW3D30-FEB2025',false);
                   if ValidDEM(ALOS) then begin
                      DEMGlb[ALOS].SaveGridSubsetGeotiff(fName, DEMGlb[ALOS].sfBoundBox2tGridLimits(bb));
                      WriteLineToDebugFile('Library load ' + fName + '   ' + SmartMemorySizeBytes(Petmar.GetFileSize(fName)));
                      CloseSingleDEM(ALOS);
                   end;
                end;
            end
            else begin
               WriteLineToDebugFile('Missing COP: ' + '  ' + fName2);
            end;
         end;
      end;
   end;

   WriteLineToDebugFile('Fix landcovers that don't cover area');
   for i := 0 to pred(theAreas.Count) do begin
      if (i mod 10 = 0) then UpdateProgressBar(i/theAreas.Count);
      AreaName := theAreas.Strings[i];
      wmDEM.SetPanelText(1,AreaName,true);
      for j := 0 to pred(TileDirs.Count) do begin
         TileDirName := MDDef.DEMIX_BaseDir + AreaName + '\' + TileDirs.Strings[j] + RefTestStr +'\';
         fName :=TileDirName + 'ref_dtm_srtm.tif';
         LCname := TileDirName + 'landcover.tif';

         if FileExists(fName) and FileExists(LCname) then begin
             LoadNewDEM(DEM,fName,false);
             LoadNewDEM(lc,lcName,false);
             DEMglb[DEM].DEMCenterPoint(Lat1,Long1);
             DEMglb[LC].DEMCenterPoint(Lat2,Long2);
             VincentyCalculateDistanceBearing(Lat1,Long2,Lat2,Long2,DistanceMeters,Bearing);
             if (DistanceMeters > 5000) then begin
                bb := DEMglb[DEM].DEMBoundBoxGeo;
                lc2 := LoadLC10LandCover(LCname,bb,false,true);
                WriteLineToDebugFile('rewrite ' + LCName);
             end;
             CloseAllDEMs;
         end;
      end;
   end;


//this option dealt with areas that had some bogus tiles, and removed them
   SourceFiles := nil;
   EGMFiles := nil;
   Findings := tStringList.Create;
   Findings.Add('AREA,SOURCE,WGS_EGM,TILES,EGM_ISSUE,TILE_ISSUE');
   StartProgress('Tile status');
   for i := 0 to pred(theAreas.Count) do begin
      if (i mod 10 = 0) then UpdateProgressBar(i/theAreas.Count);
      AreaName := theAreas.Strings[i];
      if not DEMIX_SpecialCaseRequiringMerge(AreaName) then begin
         SourceDir := MDDef.DEMIX_BaseDir + AreaName + '\source\' ;
         WGS_EGMdir := MDDef.DEMIX_BaseDir + AreaName + '\wgs_egm\';
         Petmar.FindMatchingFiles(SourceDir,'*.tif',SourceFiles,1);
         Petmar.FindMatchingFiles(WGS_EGMDir,'*.tif',EGMFiles,1);
         TileDirs := DEMIX_GetListOfTileNamesInArea(AreaName);
         if (SourceFiles.Count <> EGMFiles.Count) then EGMIssue := 'YES' else EGMIssue := '';
         if (SourceFiles.Count <> TileDirs.Count) then TileIssue := 'YES' else TileIssue := '';
         Findings.Add(AreaName + ',' + IntToStr(SourceFiles.Count) + ',' + IntToStr(EGMFiles.Count)  + ',' + IntToStr(TileDirs.Count) + ',' + EGMIssue + ',' + TileIssue);
         if (TileDirs.Count > EGMFiles.Count) then begin
            for j := 0 to pred(TileDirs.Count) do begin
               fName := WGS_EGMdir + TileDirs.Strings[j] + '.tif';
               if not FileExists(fName) then begin
                  TileDirName := MDDef.DEMIX_BaseDir + AreaName + '\' + TileDirs.Strings[j] + RefTestStr +'\';
                  if ValidPath(TileDirName) then begin
                      WriteLineToDebugFile(TileDirName);
                      TDirectory.Delete(TileDirName, True);
                  end;
               end;
            end;
         end;
      end;
   end;
   EndProgress;
   fName := MDTempDir + 'tile_inventory.dbf';
   PetDBUtils.StringList2CSVtoDB(Findings,fName);
*)
end {procedure TakeCareOfInvalidTiles};


procedure CreateLandCoverCatsInDEMIXTiles;
//(Option = udLandcoverCats)
//requires input list from the map libary with all the CopDEM tiles, created by opening DB and get list of file names
//creates 0.1x0.1 degree grids with percentage barren, forested, urban from LC100 land cover
const
   OpenMap = false;
var
  ForestGrid,BarrenGrid,UrbanGrid,
  x,y,lc : integer;
  UrbanName,BarrenName,ForestName,CopFilesFName : Pathstr;
  bb : sfBoundBox;
  CopFiles : tStringList;
  GridLimits : tGridLimits;
  ForestPC,UrbanPC,BarrenPC,WaterPC,BigLat,BigLong : float32;

       function OpenFile(fName : PathStr; var FullName : PathStr) : integer;
       begin
           FullName := DEMIX_final_DB_dir + fName + '_percent.tif';
           if FileExists(FullName) then begin
              LoadNewDEM(Result,FullName,OpenMap)
           end
           else begin
              Result := CreateNewGlobalGrid(PixelIsPoint,OpenMap, false,FloatingPointDEM, 0.1);
           end;
           DEMglb[Result].DEMHeader.ElevUnits := euPercentSlope;
       end;

       procedure CheckAndSave(Grid : integer; fName : PathStr);
       begin
          DEMglb[Grid].CheckMaxMinElev;
          DEMglb[Grid].SaveAsGeotiff(fName);
       end;

begin
   {$IfDef RecordDEMIX} WriteLineToDebugFile('CreateLandCoverCatsInDEMIXTiles in'); {$EndIf}
   CopFilesFName := DEMIX_final_DB_dir + 'cop_files_left.txt';
   if FileExists(CopFilesFName) then begin
      CopFiles := tStringList.Create;
      CopFiles.LoadFromFile(CopFilesFName);
   end
   else begin
      MessageToContinue('Create file and then retry: ' + CopFilesFName);
      exit;
   end;
   WantShowProgress := false;
   ForestGrid := OpenFile('forest',ForestName);
   BarrenGrid := OpenFile('barren',BarrenName);
   UrbanGrid := OpenFile('urban',UrbanName);

   BigLat := -70;
   while BigLat < 70 do begin
      wmDEM.SetPanelText(2,'Lat=' + IntToStr(round(BigLat)),true);
      BigLong := -180;
      while BigLong < 180 do begin
          wmDEM.SetPanelText(3,'Long=' + IntToStr(round(BigLong)),true);
          bb.ymin := BigLat;
          bb.ymax := BigLat + 10;
          bb.xmin := BigLong;
          bb.xmax := BigLong + 10;
          lc := LoadLC100LandCover('',bb,false);
          if ValidDEM(lc) then begin
              for x := 0 to 99 do begin
                 bb.xmin := BigLong + x * 0.1;
                 bb.xmax := bb.xmin + 0.1;
                 for y := 0 to 99 do begin
                    bb.ymin := BigLat + y * 0.1;
                    bb.ymax := bb.ymin + 0.1;
                    GridLimits := DEMglb[lc].sfBoundBox2tGridLimits(bb);
                    SimplifiedLandCoverPercentages(lc, GridLimits,ForestPC,UrbanPC,BarrenPC,WaterPC);
                    if (BarrenPC > 0.01) or (ForestPC > 0.01) or (UrbanPC > 0.01) then begin
                       DEMglb[BarrenGrid].SetGridElevLatLongDegree(0.05 + BigLat + 0.1 * y,0.05 + BigLong + 0.1 * x,BarrenPC);
                       DEMglb[ForestGrid].SetGridElevLatLongDegree(0.05 + BigLat + 0.1 * y,0.05 + BigLong + 0.1 * x,ForestPC);
                       DEMglb[UrbanGrid].SetGridElevLatLongDegree(0.05 + BigLat + 0.1 * y,0.05 + BigLong + 0.1 * x,UrbanPC);
                    end;
                 end;
              end;
          end
          else begin
          end;
          CloseSingleDEM(lc);
          BigLong := BigLong + 10;
      end;
      BigLat := BigLat + 10;
      CheckAndSave(BarrenGrid,BarrenName);
      CheckAndSave(ForestGrid,ForestName);
      CheckAndSave(UrbanGrid,UrbanName);
   end;
   CleanUpTempDirectory(true);
   {$IfDef RecordDEMIX} WriteLineToDebugFile('CreateLandCoverCatsInDEMIXTiles out'); {$EndIf}
end {procedure CreateLandCoverCatsInDEMIXTiles};


procedure CreateTileCatBinMap;
// (Option = udTileCatBinMap)
var
   SlopeName,BarrenName,fName2 : PathStr;
   x,y,i,j,AvgSlopeGrid,BarrenGrid,BinMap,xoffset,yoffset,cat1,cat2 : integer;
   z1,z2 : float32;
   Filters1,Labels1,Filters2,Labels2,Lowers1,Uppers1,Lowers2,Uppers2 : tStringList;
   Hist : array[1..100] of int64;
   VAT : tStringList;
begin
   SlopeName := DEMIX_final_DB_dir + 'average_tile_slope.tif';
   BarrenName :=  DEMIX_final_DB_dir + 'barren_percent.tif';
   if FileExists(SlopeName) and FileExists(BarrenName) then begin
       LoadNewDEM(AvgSlopeGrid,SlopeName,false);
       LoadNewDEM(BarrenGrid,BarrenName,false);

       ImportLandParamFiltersLong(MDDef.DEMIX_filter1_fName,Filters1,Labels1,Lowers1,Uppers1);
       ImportLandParamFiltersLong(MDDef.DEMIX_filter2_fName,Filters2,Labels2,Lowers2,Uppers2);

       BinMap := CreateNewGlobalGrid(PixelIsPoint,true, false,ByteDEM, 0.1);
       DEMglb[BinMap].DEMHeader.ElevUnits := euIntCode;

       DEMGlb[AvgSlopeGrid].SecondGridJustOffset(BarrenGrid,xoffset,yoffset);

       for i := 1 to 100 do Hist[i] := 0;

       StartProgress('Bin map');
       for x := 0 to pred(DEMglb[BinMap].DEMHeader.NumCol) do begin
          UpdateProgressBar(x/DEMglb[BinMap].DEMHeader.NumCol);
          for y := 0 to pred(DEMglb[BinMap].DEMHeader.NumRow) do begin
             if DEMglb[AvgSlopeGrid].GetElevMetersOnGrid(x,y,z1) then begin
                if DEMglb[BarrenGrid].GetElevMetersOnGrid(x+xoffset,y+yoffset,z2) then begin
                   Cat1 := 0;
                   for i := 0 to pred(Uppers1.Count) do begin
                      if (z1 >= StrToFloat(Lowers1.Strings[i])) and (z1 <= StrToFloat(Uppers1.Strings[i])) then Cat1 := succ(i);
                   end;
                   Cat2 := 0;
                   for i := 0 to pred(Uppers2.Count) do begin
                      if (z2 >= StrToFloat(Lowers2.Strings[i])) and (z2 <= StrToFloat(Uppers2.Strings[i])) then Cat2 := succ(i);
                   end;
                   if (Cat1 > 0) and (Cat2 > 0) then begin
                      DEMglb[BinMap].SetGridElevation(x,y,10*Cat1 + Cat2);
                      inc(Hist[10*Cat1 + Cat2]);
                   end;
                end;
             end;
          end;
       end;
       EndProgress;
       DEMglb[BinMap].CheckMaxMinElev;
       DEMGlb[BinMap].AreaName := 'dem_bins';
       Vat := tStringList.Create;
       Vat.add('VALUE,NAME,N,USE,COLOR');
       j := 0;
        for Cat1 := 0 to pred(Labels1.Count) do begin
           for Cat2 := 0 to pred(Labels2.Count) do begin
              i := 10*succ(Cat1) + succ(Cat2);
              Vat.Add(IntToStr(i) + ',' + Labels1.Strings[Cat1] + ' and ' + Labels2.Strings[Cat2] + ',' + IntToStr(Hist[i]) + ',Y,' + IntToStr(WinGraphColors(j)));
              inc(j);
           end;
        end;

        fName2 := NextFileNumber(MDTempDir,DEMGlb[BinMap].AreaName,'.tif');
        DEMGlb[BinMap].SaveAsGeotiff(fName2);

        fName2 := NextFileNumber(MDTempDir,DEMGlb[BinMap].AreaName,'.vat.dbf');
        StringList2CSVtoDB(vat,fName2,true);

       DEMGlb[BinMap].VATFileName := fName2;
       DEMglb[BinMap].SetUpMap(false);
   end
   else begin
      MessageToContinue('Missing ' + SlopeName + ' or ' + BarrenName);
      PickWineContestDBLocation(true);
   end;
end;


procedure DEMIX_CompareAverageSlopesByAlgorithm(StartDir : PathStr; theAreas : tStringList);
// Option in [udCompareAverageSlopesByAlgorithm]
var
   i,j,LCgrid,DEM,EVans,LSP3,LSP4,Invalid : integer;
   Fixed : int64;
   fName,TileDir : PathStr;
   Lat,Long,FUV1,FUV2,FUV3 : float64;
   TileList,Findings : tStringList;
   aLine : shortstring;

         function AverageSlope(DEM : integer) : float32;  inline;
         var
            Std : float32;
            NPts : int64;
         begin
            DEMglb[DEM].ElevationStatistics(DEMglb[DEM].FullDEMGridLimits,Result,Std,NPts);
         end;

begin
   MessageToContinue('DEMIX_CompareAverageSlopesByAlgorithm disabled');
(*
   Findings := tStringList.Create;
   aline := 'DEMIX_TILE,LAT,LONG,EVANS_SLP,SLP_CALC3,SLP_CALC4,EVANS_CAL3,EVANS_CAL4,CALC3_4';
   Findings.Add(aLine);
   WriteLineToDebugFile(aline);
   for j := 0 to pred(theAreas.Count) do begin
      wmDEM.SetPanelText(1,IntToStr(succ(j)) + '/' + IntToStr(TheAreas.Count),true);
      //AreaDirectoryNames(theAreas.strings[j],AreaDir,WGS_EGMdir,SourceDir,MergesDirFName);
      TileList := DEMIX_GetListOfTileSubdirsInArea(theAreas.strings[j]);
      for i := 0 to pred(TileList.Count) do begin
        wmDEM.SetPanelText(2,IntToStr(succ(i)) + '/' + IntToStr(TileList.Count),true);
        TileDir := AreaDir + TileList.Strings[i] + '\';
        LCgrid := OpenOneDEM(TileDir,'landcover');
        DEMGLb[lcGrid].MarkInRangeMissing(80-0.001,80+0.001,Fixed,false);
        DEM := OpenOneDEM(TileDir,'ref_DTM_srtm',LCgrid);

        Evans := CreateSlopeMap(DEM,false);
        LSP3 := RUN_LSPcalculator(DEM,'--slope',false,3);
        PerformSingleGridArithmetic(LSP3,sgaSlopedegreestopercent1,Invalid,false);
        LSP4 := RUN_LSPcalculator(DEM,'--slope',false,4);
        PerformSingleGridArithmetic(LSP4,sgaSlopedegreestopercent1,Invalid,false);
        DEMglb[DEM].DEMCenterPoint(Lat,Long);
        FUV1 := GetFUVForPairGrids(DEMglb[Evans].FullDEMGridLimits, Evans,LSP3);
        FUV2 := GetFUVForPairGrids(DEMglb[Evans].FullDEMGridLimits, Evans,LSP4);
        FUV3 := GetFUVForPairGrids(DEMglb[LSP3].FullDEMGridLimits, LSP3,LSP4);

        aline := TileList.Strings[i] + ',' + RealToString(Lat,-12,-2) + ',' + RealToString(Long,-12,-2) + ',' +
           RealToString(AverageSlope(Evans),-12,-2)  + ',' +  RealToString(AverageSlope(LSP3),-12,-2) +  ',' +  RealToString(AverageSlope(LSP4),-12,-2)  + ',' +
           RealToString(FUV1,-12,-8)  + ',' +  RealToString(FUV2,-12,-8) +  ',' +  RealToString(FUV3,-12,-8);
        WriteLineToDebugFile(aline);
        Findings.Add(aLine);
        CloseAllDEMs;
      end;
   end;
   fName := MDtempDir + 'slope_methods_compare' + '.dbf';
   PetDBUtils.StringList2CSVtoDB(Findings,fName);
   TileList.Destroy;
*)
end;


procedure CreateAverageSlopeMapInDEMIXTiles;
// (Option = udAverageSlopeMap
// requires text file with files to use for the LSP computation, from the index (filter to Cop, then list of unique FILENAMEs)
const
   OpenMap = true;
var
  AvgSlopeGrid,Lat,Long,x,y,Cop,i,ToDo,Done : integer;
  LSPunits : byte;
  LSPName : shortstring;
  Found,Fixed : int64;
  fName,CopFilesFName : Pathstr;
  Slope : float32;
  bb : sfBoundBox;
  CopFiles : tStringList;
  GridLimits : tGridLimits;
begin
   {$IfDef RecordDEMIX} WriteLineToDebugFile('CreateAverageSlopeMapInDEMIXTiles in'); {$EndIf}
   LSPUnits := euPercentSlope;
   LSPname := 'average_tile_slope';

   CopFilesFName := DEMIX_final_DB_dir + 'cop_files_left.txt';
   if FileExists(CopFilesFName) then begin
      CopFiles := tStringList.Create;
      CopFiles.LoadFromFile(CopFilesFName);
   end
   else begin
      MessageToContinue('Create file and then retry: ' + CopFilesFName);
      exit;
   end;

   HeavyDutyProcessing := true;
   MDDef.ShowWinExec := false;
   WantShowProgress := false;
   fName := DEMIX_final_DB_dir + LSPName + '.tif';
   if FileExists(fName) then begin
      LoadNewDEM(AvgSlopeGrid,fName,OpenMap)
   end
   else begin
      AvgSlopeGrid := CreateNewGlobalGrid(PixelIsPoint,OpenMap, false,FloatingPointDEM, 0.1);
      DEMglb[AvgSlopeGrid].DEMHeader.ElevUnits := LSPUnits;
   end;

   Found := 0;
   ToDo := CopFiles.Count;
   Done := 0;
   for i := pred(CopFiles.Count) downto 0 do begin
       if (i mod 10 = 0) then begin
          wmDEM.SetPanelText(1,TimeToStr(Now),true);
          wmDEM.SetPanelText(2,'One degree COP ' +  IntToStr(Done) + '/' + IntToStr(ToDo),true);
       end;
       inc(Done);
       Cop := OpenNewDEM(CopFiles.Strings[i],false);
       if ValidDEM(Cop) then begin
          DEMGLb[Cop].MarkInRangeMissing(-0.01,0.01,Fixed,false);
          Lat := round(DEMglb[Cop].DEMBoundBoxGeo.YMin);
          Long := round(DEMglb[Cop].DEMBoundBoxGeo.XMin);
          for x := 0 to 9 do begin
             bb.xmin := Long + x * 0.1;
             bb.xmax := bb.xmin + 0.1;
             for y := 0 to 9 do begin
                bb.ymin := Lat + y * 0.1;
                bb.ymax := bb.ymin + 0.1;
                GridLimits := DEMglb[Cop].sfBoundBox2tGridLimits(bb);
                Slope := DEMglb[Cop].AverageDEMslope(GridLimits);
                if (Slope > -1) then begin
                   DEMglb[AvgSlopeGrid].SetGridElevLatLongDegree(0.05 + Lat + 0.1 * y,0.05 + Long + 0.1 * x,Slope);
                   inc(Found);
                end;
             end;
          end;
          CloseSingleDEM(Cop);
          CopFiles.Delete(i);
       end;
       if (i mod 500 = 0) then begin
         wmDEM.SetPanelText(3,'n=' + IntToStr(Found),true);
         {$IfDef RecordDEMIX} WriteLineToDebugFile('files left=' + IntToStr(i) + '  tiles done=' + IntToStr(Found)); {$EndIf}
         DEMglb[AvgSlopeGrid].CheckMaxMinElev;
         DEMglb[AvgSlopeGrid].SaveAsGeotiff(fName);
         DEMglb[AvgSlopeGrid].SelectionMap.DoBaseMapRedraw;
         CleanUpTempDirectory(true);
         if (CopFiles.Count > 0) then CopFiles.SaveToFile(CopFilesFName)
         else DeleteFileIfExists(CopFilesFName);
       end;
   end;
   CopFiles.Destroy;
   HeavyDutyProcessing := false;
   {$IfDef RecordDEMIX} WriteLineToDebugFile('CreateAverageSlopeMapInDEMIXTiles out'); {$EndIf}
end;


procedure DEMIX_UTM_based_processing(Option : integer; ForceAllAreas : boolean = false; AddChars : boolean = false);
var
   fName,AreaLock : PathStr;
   AreaName,aLine : ShortString;
   theFiles,theDEMs,TheAreas,Report,Report2{,TheTiles} : tStringList;
   I,j,db : Integer;
   CanLimitAreas : boolean;

       function MergeThem(fName : PathStr; Collection : shortstring; SaveCSV : boolean; AddChars : boolean = false) : PathStr;
       begin
           {$IfDef RecordDEMIX} writeLineToDebugFile('Start MergeThem: ' + fName + ' get files=' + IntToStr(TheFiles.Count)); {$EndIf}
           wmDEM.SetPanelText(2,'Merge csv',true);
           db := MergeMultipleCSVorTextFiles(nil,TheFiles,fname);
           {$IfDef RecordDEMIX} writeLineToDebugFile('Merge success'); {$EndIf}
           if ValidDB(db) then begin
               if AddChars then begin
                   {$IfDef RecordDEMIX} writeLineToDebugFile('Add characteristics'); {$EndIf}
                   wmDEM.SetPanelText(2,'Koppen class',true);
                   AddKoppenClassToDB(Db);
                   wmDEM.SetPanelText(2,'Canopy height',true);
                   AddCanopyHeightToDEMIXDB(DB);
                   wmDEM.SetPanelText(2,'Biomes',true);
                   AddBiomesToDEMIXdb(DB);
                   wmDEM.SetPanelText(2,'',true);
               end;
               {$IfDef RecordDEMIX} writeLineToDebugFile('Add collection'); {$EndIf}
               wmDEM.SetPanelText(2,'Collection name',true);
               GISdb[db].MyData.InsureFieldPresentAndAdded(ftString,'COLLECTION',48);
               GISdb[db].FillFieldWithValue('COLLECTION',LastSubDir(Collection));
               if SaveCSV then begin
                  Result := ChangeFileExt(fName,'.csv');
                  GISdb[db].ExportToCSV(Result,',');
               end;
           end;
           wmDEM.SetPanelText(2,'',true);
           {$IfDef RecordDEMIX} writeLineToDebugFile('Done MergeThem: ' + fName); {$EndIf}
       end;

var
   //Collections,SecondRound : tStringList;
   WhereCSV,{CollectionDir,}StartDir : PathStr;
   dbName, {CollectionName,}ResStr : shortstring;
   aCollection : integer;
begin {procedure DEMIX_UTM_based_processing}
   {$IfDef RecordDEMIX} HighLightInDebugFile('DEMIX_UTM_based_processing in, option=' + IntToStr(Option) + AvailPhysMemStr); {$EndIf}

   GetDEMIXpaths(True);
   if not ValidPath(MDDef.DEMIX_BaseDir) then begin
      GetDOSPath('DEMIX base path',MDDef.DEMIX_BaseDir);
      if not ValidPath(MDDef.DEMIX_BaseDir) then exit;
   end;

   if Option = udWGSEGM2008 then begin
      MakeSourceHRDEM_WGS84_EGM2008;
      exit;
   end;

   SaveBackupDefaults;
   HeavyDutyProcessing := true;
   MDdef.ShowWinExec := false;

   theAreas := nil;
   theFiles := nil;
   if StatsMode(Option) = FUVoneSec then begin
     StartDir := MDDef.DEMIX_BaseDir + 'aa_DEM1sec';
     ResStr := 'DEM1sec';
   end
   else if StatsMode(Option) = FUV15m then begin
     StartDir := MDDef.DEMIX_BaseDir + 'aa_DEM15m\';
     ResStr := 'DEM15m';
   end
   else if (Option in [udClearAreaLocks]) then begin
      Petmar.FindMatchingFiles(MDDef.DEMIX_BaseDir,'aa_arealocked.txt',TheFiles,6);
      for i := 0 to pred(TheFiles.Count) do begin
         DeleteFileIfExists(TheFiles.Strings[i]);
      end;
      {$IfDef RecordDEMIX} WriteLineToDebugFile('Area locks cleared, n=' + IntToStr(TheFiles.Count)); {$EndIf}
   end
   else begin
     MessageToContinue('Incorrect option set in GetNamesForMode');
   end;


   {$IfDef RecordDEMIX} HighLightInDebugFile('StartDir=' + StartDir); {$EndIf}

   if (Option in [udMergeMixedFUV,udMergeDiffDist,udMergeTileStats,udMergeMixedFUV15m,udMergeDiffDist15m,udMergeTileStats15m]) then begin
      {$IfDef RecordDEMIX} writeLineToDebugFile('Merge option=' + IntToStr(Option) + '  DEMIX_baseDir=' + StartDir); {$EndIf}
      wmDEM.SetPanelText(2,'Start merge',true);
      if (Option in [udMergeTileStats,udMergeTileStats15m]) then begin
        dbName := 'tile_stats_DB';
        dbDir := 'aa_tile_stats\';
      end
      else if (Option in [udMergeMixedFUV,udMergeMixedFUV15m]) then begin
        dbName := 'mixed_fuv_DB';
        dbDir := 'aa_fuv_results\';
      end
      else if (Option in [udMergeDiffDist,udMergeDiffDist15m]) then begin
        dbName := 'diff_distrib_DB';
        dbDir := 'aa_diff_dist_results\';
      end;
      TheFiles := nil;
      Petmar.FindMatchingFiles(StartDir + dbDir,'*.csv',TheFiles,2);
      if (theFiles.Count = 0) then begin
         MessageToContinue('No CSV files to merge');
      end
      else begin
         {$IfDef RecordDEMIX} writeLineToDebugFile(StartDir + dbDir + '  files=' + IntToStr(TheFiles.Count)); {$EndIf}
         //for i := 0 to pred(TheFiles.Count) do SecondRound.Add(TheFiles.Strings[i]);
         if (Option in [udMergeTileStats,udMergeTileStats15m]) then fName := StartDir + dbName +  '_' + ResStr + '.dbf'
         else fName := StartDir + dbName +  '_' + ResStr + '_' + CurrentTimeForFileName(false) + '.dbf';
         {$IfDef RecordDEMIX} writeLineToDebugFile('Merge=' + fName); {$EndIf}
         db := MergeMultipleCSVorTextFiles(nil,TheFiles,fname);
      end;
   end
   else if (Option in [13,14,udMergeDTMDSMcompare,udMergeCopDTMDSMcompare,udMergeGDEMslopeResolution]) then begin
       theFiles := nil;
       if (Option in [udMergeDTMDSMcompare]) then begin
           MDdef.DEMIX_tile_chars_fname := MDDef.DEMIX_BaseDir + 'HRDEM_DSM_DTM_compare_' + LastSubDir(MDDef.DEMIX_BaseDir) + '_' + CurrentTimeForFileName(false) + '.dbf';
           WhereCSV := MDDef.DEMIX_BaseDir + 'aa_hrdem_compare_dsm_dtm\';
       end;
       if (Option in [udMergeCopDTMDSMcompare]) then begin
           MDdef.DEMIX_tile_chars_fname := MDDef.DEMIX_BaseDir + 'GDEM_DSM_DTM_compare_' + LastSubDir(MDDef.DEMIX_BaseDir) +  '_' + CurrentTimeForFileName(false) + '.dbf';
           WhereCSV := MDDef.DEMIX_BaseDir + 'aa_gdem_compare_dsm_dtm\';
       end;
       if (Option in [udMergeGDEMslopeResolution]) then begin
           MDdef.DEMIX_tile_chars_fname := MDDef.DEMIX_BaseDir + 'GDEM_slope_resolution_' + LastSubDir(MDDef.DEMIX_BaseDir) +  '_' + CurrentTimeForFileName(false) + '.dbf';
           WhereCSV := MDDef.DEMIX_BaseDir + 'aa_gdem_slope_by_dem_resolution\';
       end
       else if (Option in [13,14]) then begin
           MessageToContinue('Currently disabled');
       end;
       if ValidPath(WhereCSV) then begin
          Petmar.FindMatchingFiles(WhereCSV,'*.csv',TheFiles,2);
       end
       else begin
          Petmar.FindMatchingFiles(WhereCSV,'*.csv',TheFiles,2);
       end;
       if (theFiles.Count > 0) then begin
          MergeMultipleCSVorTextFiles(nil,theFiles,MDdef.DEMIX_tile_chars_fname);
       end;
   end
   else if (Option = udAverageSlopeMap) then begin
      CreateAverageSlopeMapInDEMIXTiles;
   end
   else if (Option = udLandcoverCats) then begin
      CreateLandCoverCatsInDEMIXTiles;
   end
   else if (Option = udTileCatBinMap) then begin
      CreateTileCatBinMap;
   end
   else if (Option in [udClearAreaLocks]) then begin
   end
   else begin
      CanLimitAreas := not ( (Option in [3,udCSVReportByArea,udClearAreaLocks]) or ForceAllAreas);
      if Option in [udCreate15m,udCreateTiles] then begin
         //need to go to the source directory
         theAreas := DEMIX_AreasWanted(MDDef.DEMIX_BaseDir + 'aa_ref_HRDEM\',CanLimitAreas);
      end
      else begin
         //need to use this version of the test tiles
         theAreas := DEMIX_AreasWanted(StartDir,CanLimitAreas);
      end;
      if (TheAreas.Count = 0) then begin
          {$IfDef RecordDEMIX} WriteLineToDebugFile('No Selected areas='); {$EndIf}
          exit;
      end;
      if (TheAreas.Count > 0) then begin
          {$IfDef RecordDEMIX} WriteLineToDebugFile('Selected areas=' + IntToStr(theAreas.Count) + '  ' + AvailPhysMemStr); {$EndIf}
          if (Option in [udFileFillReport]) then DEMIX_FileFill(StartDir,theAreas)
          else if (Option = udTileBoundingBoxes) then DEMIX_Tile_BoundingBox(StartDir,theAreas)
          else if Option in [udInvalidTiles] then TakeCareOfInvalidTiles(theAreas)
          else if (Option in [3,udCSVReportByArea]) then DEMIX_UTM_AreaTileSurvey(theAreas)
          else if (Option in [udSourceFileSurvey]) then DEMIX_SourceFileSurvey(StartDir,theAreas)
          else if (Option in [udCompareLandCover]) then DEMIX_CompareLandcovers(StartDir,theAreas)
          else if (Option in [udCompareAverageSlopesByAlgorithm]) then DEMIX_CompareAverageSlopesByAlgorithm(StartDir,theAreas)
          else if (Option in [udDeleteResultsCSVsForAreas]) then DEMIX_SelectivelyDeleteCSVresults(theAreas);
          Report := nil;
          Report2 := Nil;
          if (Option in [udPixelGeometrySlope,udAverageTileElevations]) then begin
             Report := tStringList.Create;
             Report2 := tStringList.Create;
             aline := 'DEMIX_TILE,AREA,LAT,LONG,REF_SRTM,REF_ALOS,REF_GEDTM,REF_COP,REF_ALOS1';
             theDEMs := GetListOfTestDEMsinUse;
             for j := 0 to pred(theDEMs.Count) do aLine := aline + ',' + theDEMs.Strings[j];
             Report.Add(aLine);
             Report2.Add(aLine);
             theDEMs.Destroy;
          end;
          if (Option = udInventory15m) then begin
             Report := tStringList.Create;
             Report.Add('AREA,DEMIX_TILE,COMPLETE,REF_RELIEF,MISSING');
          end;
          if (Option = udInventoryCSV15m) then begin
             Report := tStringList.Create;
             Report.Add('AREA,TILE_STATS,DIFF_DIST,MIXED_FUV');
          end;
            for i := 0 to pred(TheAreas.Count) do begin;
               AreaName := theAreas.Strings[i];
               AreaProgress := IntToStr(succ(i)) + '/' + IntToStr(theAreas.Count) + '  ' + AreaName;
               if (Option in [udCreate15m,udCreateTiles]) then AreaLock := MDDef.DEMIX_BaseDir + 'aa_ref_HRDEM\' + AreaName + '\aa_arealocked.txt'
               else AreaLock := StartDir + AreaName + '\aa_arealocked.txt';
               wmDEM.SetPanelText(0,TimeToStr(Now),true);
               wmDEM.SetPanelText(1,AreaProgress,true);
               if FileExists(AreaLock) then begin
                   {$IfDef RecordDEMIX} WriteLineToDebugFile(theAreas.Strings[i] + ' ' + IntToStr(i) + '/' + IntToStr(theAreas.Count) + ' Area locked'); {$EndIf}
               end
               else begin
                   {$IfDef RecordDEMIX} WriteLineToDebugFile(theAreas.Strings[i] + ' Area ' + IntToStr(i) + '/' + IntToStr(theAreas.Count) + ' started  ' + AvailPhysMemStr); {$EndIf}
                   theAreas.SaveToFile(AreaLock);
                   if (Option in [udCreateTiles]) then UTMbasedtilescreation(AreaName);
                   if (Option in [udFUVCalc,udFUVpartials,udFUVcurves,udDiffDistribStat,udInterpolatedFUVs]) then UTMbasedStats(StartDir,Option,AreaName);
                   if (Option in [udPixelGeometrySlope,udAverageTileElevations]) then UTMbasedStats(StartDir,Option,AreaName,Report,Report2);
                   if (Option in [udTileStats]) then DEMIX_tile_statistics(Option,AreaName,StartDir);
                   if (Option in [udCreate15m,udInventory15m,udTileStats15m,udDiffDist15m,udFUV15m,udInventoryCSV15m]) then begin
                                                   if (UpperCase(Copy(AreaName,1,3)) = 'NO_') then begin
                                                       //challenges with special UTM zones in Norway, not used for GED-15
                                                   end
                                                   else if (UpperCase(Copy(AreaName,1,3)) = 'CH_') then begin
                                                       //wrong UTM zone, clipping problem, not used for GED-15
                                                   end
                                                   else begin
                                                      if (Option in [udCreate15m]) then Create15mFiles(StartDir,AreaName);
                                                      if (Option = udInventory15m) then Inventory15mFiles(AreaName,Report);
                                                      if (Option = udInventoryCSV15m) then Inventory15mCSVFiles(StartDir,AreaName,Report);
                                                      if (Option = udTileStats15m) then DEMIX_tile_statistics(Option,AreaName,StartDir);
                                                      if (Option in [udDiffDist15m,udFUV15m]) then UTMbasedStats(StartDir,Option,AreaName,Report,Report2);
                                                   end;
                                                end;

                 DeleteFileIfExists(AreaLock);
              end;
          end;
       end;
       if Option = udInventory15m then begin
          fName := MDTempDir + 'inventory_15m_' + CurrentTimeForFileName(false) + '.dbf';
          PetDBUtils.StringList2CSVtoDB(Report,fName);
       end;
       if (Option = udInventoryCSV15m) then begin
          fName := MDTempDir + 'inventory_15m_CSV' + CurrentTimeForFileName(false) + '.dbf';
          PetDBUtils.StringList2CSVtoDB(Report,fName);
       end;

       if (Option in [udPixelGeometrySlope,udAverageTileElevations]) then begin
           fName := DEMIX_final_DB_dir + 'Average_tile_slope_' + CurrentTimeForFileName(false) + '.dbf';
           PetDBUtils.StringList2CSVtoDB(Report,fName);
           fName := DEMIX_final_DB_dir + 'Average_tile_elevation_' + CurrentTimeForFileName(false) + '.dbf';
           PetDBUtils.StringList2CSVtoDB(Report2,fName);
       end;
   end;
   if (theAreas <> nil) then TheAreas.Destroy;
   EndDEMIXProcessing;
   HeavyDutyProcessing := false;
   wmDEM.ClearStatusBarPanelText;
   NoDBPlots := false;
   RestoreBackupDefaults;
   {$IfDef RecordDEMIX} HighLightInDebugFile('DEMIX_UTM_based_processing out, DEMIX_baseDir=' + MDDef.DEMIX_BaseDir + AvailPhysMemStr); {$EndIf}
end {procedure DEMIX_UTM_based_processing};




