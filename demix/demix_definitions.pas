unit demix_definitions;

{^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^}
{ Part of MICRODEM GIS Program           }
{ PETMAR Trilobite Breeding Ranch        }
{ Released under the MIT Licences        }
{ Copyright (c) 1986-2026 Peter L. Guth  }
{________________________________________}


// DEMIX options under active development.
//Some options are hard coded and not error-trapped, and some options may not longer work.  Used with caution

{$I nevadia_defines.inc}


{$Define IncludeDEMIX_external_programs}


{$IfDef RecordProblems}   //normally only defined for debugging specific problems
   //{$Define TrackCriteriaList}
   {$Define RecordDSM_DTMpairs}
   {$Define RecordDEMIX}
   //{$Define RecordNeoDEMIX}
   //{$Define RecordDEMIXFilters}
   //{$Define RecordDEMIXRefDEM}
   //{$Define Rec_DEMIX_Landcover}
   //{$Define RecordDEMIX_evaluations_graph}
   //{$Define RecordComputeDEMIX_Diff_Dist}
   //{$Define RecordDEMIXLSgrids}
   //{$Define RecordDEMIXhillshades}
   //{$Define RecordDEMIXStart}
   //{$Define RecordDEMIXsave}

   //{$Define RecordOpenExternalProgramGrids}
   //{$Define RecordDEMIXLoad}
   //{$Define RecordTestDEMstart}
   //{$Define TrackAverageStats}
   //{$Define RecordDEMIX_CONIN}
   //{$Define RecordGridFromVector}
   //{$Define Record3DEPX}
   //{$Define Record3DEPXFull}
   //{$Define RecordCreateHalfSec}
   //{$Define RecordHalfSec}
   //{$Define RecordTileStats}
   //{$Define Record3DEPXAlreadyDone}
   //{$Define RecordDEMIX_colors}
   //{$Define RecordTileProcessing}
   //{$Define RecordDEMIXties}   //only enable for small test DB, or tracking crash
   //{$Define Record3DEPXFull}
   //{$Define RecordDEMIXNames}

   //{$Define RecordCriteriaEvaluation}
   //{$Define RecordDEMIXSortGraph}
   //{$Define RecordGridCompare}
   //{$Define RecordUseTile}
   //{$Define RecordDatums}

   //{$Define RecordDEMIXMovies}
   //{$Define ShowDEMIXWhatsOpen}
{$EndIf}


interface

uses
//needed for inline of core DB functions
   Petmar_db,
   Data.DB,

   {$IfDef UseFireDacSQLlite}
      FireDAC.Stan.ExprFuncs,
      FireDAC.Stan.Intf, FireDAC.Stan.Option, FireDAC.Stan.Param,
      FireDAC.Stan.Error, FireDAC.DatS, FireDAC.Phys.Intf, FireDAC.DApt.Intf,
      FireDAC.Stan.Async, FireDAC.DApt, FireDAC.UI.Intf, FireDAC.Stan.Def,
      FireDAC.Stan.Pool, FireDAC.Phys, FireDAC.Comp.Client, FireDAC.Comp.DataSet,
      FireDAC.Phys.SQLite, FireDAC.Comp.UI,
   {$EndIf}

   {$IfDef UseTDBF}
      dbf,
   {$EndIf}

   {$IfDef UseTCLientDataSet}
      DBClient,
   {$EndIf}
//end core DB functions definitions

    System.SysUtils,System.Classes,System.UITypes,System.Diagnostics,
    StrUtils,dbGrids,
    VCL.ExtCtrls,VCL.Forms, VCL.Graphics, VCL.Controls,VCL.StdCtrls,
    WinAPI.Windows,
    Petmar,Petmar_types,BaseGraf,
    DEMDefs;

const
   JustTileStats : boolean = false;
   MaskForDiluvium = false;

const
   MaxTiles = 3500;
   MaxCriteria = 20;
   MaxAreas = 250;
   MaxClusters = 20;
   MaxDEMs = 10;

const
   DEMIX_vert_datum_code : integer = 0;


const
   udCreateTiles = 1;
   udFUVCalc = 2;
   udPixelGeometrySlope = 4;
   udTileStats = 5;
   udMergeMixedFUV = 6;
   udMergeTileStats = 8;

   udFUVpartials = 9;
   udFUVcurves = 10;
   udDiffDistribStat = 11;
   udMergeDiffDist = 12;
   udWGSEGM2008 = 21;
   udFileFillReport = 31;
   udDeleteResultsCSVsForAreas = 32;
   udInvalidTiles = 33;
   udCSVReportByArea = 34;
   udClearAreaLocks = 35;
   udAverageTileElevations = 36;
   udSourceFileSurvey = 37;
   udCompareLandCover = 38;
   udAverageSlopeMap = 39;
   udLandcoverCats = 40;
   udTileBoundingBoxes = 41;
   udZipSourceFiles = 42;
   udTileCatBinMap = 43;
   udMergeDTMDSMcompare = 44;
   udMergeCopDTMDSMcompare = 45;
   udCompareAverageSlopesByAlgorithm = 46;
   udInterpolatedFUVs = 47;
   udMergeGDEMslopeResolution = 48;

   udCreate15m = 51;
   udInventory15m = 52;
   udTileStats15m = 53;
   udDiffDist15m = 54;
   udFUV15m = 55;
   udMergeMixedFUV15m = 56;
   udMergeDiffDist15m = 57;
   udMergeTileStats15m = 58;
   udInventoryCSV15m = 59;

const
   DEMIXOpenMap = false;
   DEMIXCloseMap = true;

   DEMisDSM = 1;
   DEMisDTM = 2;

   MeanParams : array[1..3] of shortstring = ('ELVD_MEAN','SLPD_MEAN','RUFD_MEAN');
   StdDevParams : array[1..3] of shortstring = ('ELVD_STD','SLPD_STD','RUFD_STD');
   MedianParams : array[1..3] of shortstring = ('ELVD_MED','SLPD_MED','RUFD_MED');

   DiffParams : array[1..3] of shortstring = ('ELVD','SLPD','RUFD');
   ParamSuffixes : array[1..5] of shortstring = ('_AVD','_STD','_MAE','_RMSE','_LE90');
   ShortParamSuffixes : array[1..5] of shortstring = ('AVD','STD','MAE','RMSE','LE90');
   LongParamSuffixes : array[1..10] of shortstring = ('MIN','MAX','MEAN','AVD','STD','MED','RMSE','MAE','LE90','N');

   NumTileCharacters = 13;
   TileCharacters : array[1..NumTileCharacters] of shortstring = ('AVG_ELEV','AVG_ROUGH','AVG_SLOPE','RELIEF','MIN_ELEV','MAX_ELEV',
         'BARREN_PC','FOREST_PC','URBAN_PC','WATER_PC',  'BIOME_NAME','KOPPEN','CANOPY_HT');

   RefDEMType : array[1..2] of shortstring = ('DSM','DTM');

   RefDEMFieldNames : array[1..6] of shortstring = ('RFDSM_ALOS','RFDTM_ALOS','RFDSM_SRTM','RFDTM_SRTM','RFDSM_COP','RFDTM_COP');

   NumLandTypes = 8;
   LandTypes : array[1..NumLandTypes] of shortstring = ('ALL','FLAT','GENTLE','STEEP','CLIFF','URBAN','FOREST','BARREN');
   opByCluster = 1;
   opByDEM = 2;

   TileStatsString = 'AREA,DEMIX_TILE,LAT,LONG';
   AreaString = ',DEM,REF_TYPE,LAND_TYPE,LANDTYP_PC';
   SlopeDiffStatsString = ',SLPD_MIN,SLPD_Max,SLPD_Mean,SLPD_AVD,SLPD_STD,SLPD_MED,SLPD_RMSE,SLPD_MAE,SLPD_LE90,SLPD_N';
   ElevDiffStatsString = ',ELVD_MIN,ELVD_Max,ELVD_Mean,ELVD_AVD,ELVD_STD,ELVD_MED,ELVD_RMSE,ELVD_MAE,ELVD_LE90,ELVD_N';
   RufDiffStatsString = ',RUFD_MIN,RUFD_Max,RUFD_Mean,RUFD_AVD,RUFD_STD,RUFD_MED,RUFD_RMSE,RUFD_MAE,RUFD_LE90,RUFD_N';

const
   MaxDEMIXDEM = 15;
   NumDEMIXtestDEM : integer = 0;
   NewFormatDEMIXDB : integer = 0;
   DEMIXtraditional = 1;
   DEMIXneo         = 2;
   DEMIXanalysismode : integer = 1;

var
   DEMIXDEMTypeName,                                           //name of folder with the DEMs, in case there are multiple versions
   DEMIXshort     : array[1..MaxDEMIXDEM] of shortstring;      //short name used to identify DEM (comparing of multiple versions not currently implemented)
   DEMIXDEMcolors : array[1..MaxDEMIXDEM] of tPlatformColor;
   CriteriaFamily : shortstring;
   DEMIXModeName : shortstring;
   DEMIXMode : integer;

type
   tDEMIXindexes = array[1..MaxDEMIXDEM] of integer;
   tDEMIXfloats = array[1..MaxDEMIXDEM] of float32;

const
   Ref1SecPointStr = '_ref_1sec_point';
   Ref1SecAreaStr =  '_ref_1sec_area';
   Ref1_5SecPointStr = '_ref_1.5x1sec_point';
   //RefTestStr = '_ref_test_dem';

const
   yasBestEval = 0;
   yasSlope = 1;
   yasRuff = 2;
   yasRelief = 3;
   yasBarren = 4;
   yasForest = 5;
   yasLatitude = 6;
   yasBestEvalColoredBySlope = 7;

var
   RefDEMs,TestDEMs,
   UsingRefDEMs,
   RefSlopeMap,RefRuffMap,RefRRI,RefTPI,
   RefHillshade,TestHillshade,TestTPI,
   SlopeMap,TestRuffMap,TestRRI : tDEMIXindexes;

   TestSeries : array[1..MaxDEMIXDEM] of shortstring;
   DEMIX_DB,HalfSecRefDTM,HalfSecRefDSM,HalfSecDTM,HalfSecALOS,HalfSecCOP,
   DEMIXRefDEM,RefDTMpoint,RefDTMarea,RefDSMpoint,RefDSMarea, COPRefDTM, COPRefDSM : integer;

   DEMIX_Base_DB_Path,
   DEMIX_final_DB_dir,
   DEMIX_GIS_dbName,

   DEMIX_criteria_tolerance_fName,
   SSIMresultsDir, FUVresultsDir, PartialsResultsDir,CurvaturesResultsDir,

   GeomorphonsDir,
   DEMIX_diff_dist,

   DEMIX_Ref_1sec,DEMIX_Ref_dsm_1sec,DEMIX_test_dems,
   DEMIX_Under_ref_dtm,DEMIX_Under_test_dems,                //locations for the 1" DEMs used in comparison

   DEMIX_Ref_Half_sec,
   DEMIX_area_lc100,
   DEMIX_area_dbName,
   DEMIX_Ref_Merge,

   AreaListFName,LocalDatumAddFName,LocalDatumSubFName,
   RefDSMPointFName,RefDSMareaFName,RefDTMPointFName,RefDTMareaFName, COPRefDTMFName,COPRefDSMFName : PathStr;

//create or edit database
   procedure MakeDBForParamStats(Option,DBonTable : integer);
   procedure DEMIX_SSIM_FUV_transpose_kmeans_new_db(DBonTable : integer);
   procedure ModeOfDifferenceDistributions;
   procedure AddTileCharacteristicsToDB(DBonTable : integer);
   function ComputePowerFitForAllTiles(db : integer; PowerLaw : boolean = true) : integer;

   procedure EvalRangeAndBestEvalForCriterion(DBonTable : integer);
   procedure MergeCSV(Mode : integer);
   procedure AddPercentPrimaryData(DBonTable : integer);
   procedure IdentifyDSM_DTMpair(DBonTable : integer);
   procedure DSM_DTM_DifferFromLandcover(dbOnTable : integer);
   procedure DSM_gt_DTM_1(db : integer);
   procedure IdentifyDSMorDTM(dbOnTable : integer);


//clusters function
   procedure TileCharateristicsWhiskerPlotsByCluster(DBonTable : integer; NoFilteringToGetAllTiles : boolean; FilterToUse : tStringList = Nil; {UseStringsInCriterion : boolean = false;} SingleCriterion : shortstring = '');
   procedure DEMIX_COP_clusters_tile_stats(DBonTable : integer);
   procedure DEMIX_clusters_per_tile(DBonTable : integer);

   procedure DEMIX_SSIM_FUV_clusters_diversity_graphs(DBonTable : integer; ColorByDEM : boolean = true);
   function DEMIX_SSIM_FUV_cluster_sensitivity_graph(DBonTable : integer) : tThisBaseGraph;
   function DEMIX_SSIM_FUV_clusters_graph(DBonTable : integer) : tThisBaseGraph;


//inventory and reports
   //procedure DeleteFilesForATestArea(StartDir : PathStr));
   procedure EvalRangeAndStatsByCriterion(DBonTable : integer; aField : shortstring = '');
   procedure InventoryCriteriaEachDEMIXtile(DB : integer);
   //procedure FindTilesInAreaForCoast;
   procedure InventoryAreasAndTilesByCountry(DB : integer);



{$IfDef IncludeDEMIX_external_programs}
   procedure ClearDerivedGrids;
   function ExternalProgramOutPutFile(i : integer; aProgram,Param,AreaName : shortstring; IsPoint : boolean) : PathStr;
   //this should be rolled into a DEMIX_grid object; for now it is global variables

         //the newer code using a set of arrays for the point and area DEMs, which can have corresponding array for derived grids like slope
         //-1 for the high latitude (currently none for area grid),
         //0 for the 1" reference,
         // >=1 for test DEMs
         type
            tDEM_int_array = array [-1..MaxDEMIXDEM] of integer; //-1 for high latitude ref DEM, 0 for ref DEMs, others for the test DEMs
         var
            NumPtDEMs,
            NumAreaDEMs : integer;
            PointDEMs,AreaDEMs,      //used for referenced and test DEMs
            AreaGrids,PointGrids,    //used for derived parameters
            AreaGrids2,PointGrids2,  //used for parameters created at the same time (slope/roughness, openness upward and downward
            PtSSIMGrids, AreaSSIMGrids : tDEM_int_array;
            dmxFirstPoint,dmxFirstArea : integer;

         procedure InitializePointAndAreaGrids(var PointGrids,AreaGrids : tDEM_int_array; InitValue : integer = 0);
         function RefGridForThisPointGrid(WhatGroup : tDEM_int_array; i : integer) : integer;
         procedure ShowDEMIXgrids(WhatFor : shortstring; PointGrids,AreaGrids : tDEM_int_array);

         //grids created by MICRODEM
         function CreateDEMIXDerivedGrids(Which : shortstring; AreaName : shortstring; OpenMaps : boolean = false; SaveMaps : boolean = false) : shortstring;
         procedure CreateDEMIXSlopeRoughnessGrids(AreaName : shortstring; OpenMaps : boolean = false; SaveMaps : boolean = false);
         function CreateDEMIXOpennessGrids(AreaName : shortstring; OpenMaps : boolean = false; SaveMaps : boolean = false) : shortstring;

         //links to grids created by other programs
         function OpenGridsCreatedByExternalProgram(OpenMaps : boolean; aProgram,AreaName,Param : shortString; var PointGrids,AreaGrids : tDEM_int_array) : boolean;
         procedure WBT_CreateDEMIX_GeomorphonGrids(OpenMaps : boolean = false);
         procedure WBT_CreateDEMIX_HANDGrids(OpenMaps : boolean = false);
         procedure WBT_CreateDEMIX_Flow_AccumulationGrids(Log : boolean; OpenMaps : boolean = false);

         procedure LSP_Calc_Grids(kwat : shortstring; OpenMaps : boolean = false);
         function SAGACreateDEMIX_ConIn_Grids(OpenMaps : boolean; AreaName,aParam : shortstring) : boolean;
         procedure CreateLSPgrids(OpenMaps : boolean; Param,AreaName : shortstring; var PointGrids,AreaGrids : tDEM_int_array);
{$EndIf}


procedure TrimReferenceDEMsToDEMIXtiles;

function AreDEMIXscoresInDB(db : integer) : boolean;

procedure CriteriaInFUVdb(db : integer);

procedure ClusterCompositionByDBfield(DBonTable : integer);
procedure ClusterFrequencyForSelectedField(DBonTable : integer);
procedure AreasInClusters(DB : integer);

procedure FilterTableForDEMIXevaluation(DBonTable,Value : integer; anOperator : shortString = '<=');

procedure MakeTerrainGridsFromMICRODEM(DataDir : PathStr; DEMIndex : integer; IsPoint : boolean);

function LinkedGraphofCriteriaEvaluations(DBonTable : integer; What : shortstring; ClusterOption : boolean): tThisBaseGraph;

function ID_DEMIX_DB_type(db : integer) : byte;

procedure MakeLandParamFilters(LandParam : shortstring; var GeomorphFilters,Labels : tStringList; BinSize : integer = 0);
procedure ImportLandParamFilters(fName : PathStr; var GeomorphFilters,Labels : tStringList);
procedure ImportLandParamFiltersLong(fName : PathStr; var GeomorphFilters,Labels,Lowers,Uppers : tStringList);

function ContinueExperimentalDEMIX : boolean;
function NoSuffixCriterion(Criterion : shortstring) : shortstring;
procedure TrackCriteriaList(UseLSPs : tStringList; Where : shortstring);

function InsureFUVinLSPname(aName : shortstring) : shortstring;
function CreateSingleLSPGrid(OpenMaps : boolean; DEM : integer; Param : shortstring) : integer;

function GetDSMandDTMTileNamesFromLatLong(DBonTable : integer; Lat,Long : float64; var DTMName,DSMName : PathStr): boolean;
function GetDSMandDTMFileNamesFromLatLong(DBonTable : integer; Lat,Long : float64; var DTMName,DSMName : PathStr): boolean;
function IdentifyDEMIXtileAsDTMorDSM(Tile : shortString) : shortstring;
function GeneralizeReferenceName(Name : shortstring) : shortstring;

procedure MakeCSVforHRDEMComparison(DB : integer);
procedure MakeCSVforGDEMcompareDSMtoDTM(DBonTable : integer);

function RemoveCountryFromTileName(Tile : shortString) : shortstring;
function RemoveAreaFromTileName(Area,Tile : shortString) : shortstring;
procedure RemoveInvalidCriterion(var sl : TStringList);

procedure LoadTwoDEMIXfilters(var ComboBox6,ComboBox7 : tComboBox);
function ExtractKeyFilterName(fName : shortstring) : shortstring;
function ExpandFullFilterName(fName : shortstring) : PathStr;
function AreaWithMergingFiles(AreaName : shortstring) : boolean;

function GetVertHorizDatums(AreaName : shortstring; MergefName : PathStr; var HorizDatum,VertDatum,UTMzone : shortstring) : boolean;



procedure MakeCSVforGDEMslopes(DB : integer);
procedure MakeCSVforGDEM_average_tile_slope(DBonTable : integer);
function TileNameGDEMorHRDEM(db : integer) : shortstring;

function DEMIX_HRDEM_DB(db : integer) : boolean;
function DEMIX_GDEM_DB(db : integer) : boolean;
function DEMIX_SpecialCaseRequiringMerge(AreaName : shortstring) : boolean;
function TileCharacteristicsInDB(DB : integer) : boolean;
function IsDEMIX_signedCriterion(Criterion : shortstring) : boolean;

function HRDEMresolutionFilter(db : integer) : shortstring;
function HRDEMresolutionFilterRange(db : integer) : shortstring;

function DEMIX_GetListOfAreas(StartDir : PathStr) : tStringList;
function DEMIX_GetListOfPossibleAreasPaths(StartingDir : PathStr; AreaName : shortstring) : tStringList;
function DEMIX_GetListOfTileSubDirPathsInArea(StartingDir : PathStr; AreaName : shortstring) : tStringList; //these have '_ref_test_dem' plus the tile name
function DEMIX_GetListOfTileNamesInArea(StartingDir : PathStr; AreaName : shortstring) : tStringList;
//function DEMIX_TileNameFromSubDir(Tile : shortstring) : shortstring;
//function DEMIX_GetListOfTileNamesInArea(StartingDir : PathStr; AreaName : shortstring) : tStringList;
//procedure AreaDirectoryNames(AreaName : shortstring; var AreaDir,WGS_EGMdir,SourceDir,MergesDirFName : PathStr);
function DSMandDTMtileNameMatch(DSMname,DTMname : shortString) : boolean;
procedure AddCountryColorToDB(DBonTable : integer);
function CountryColor(Country : shortstring) : tColor;

function CommonTileStats(DBonTable : integer) : shortstring;
function CommonTileStatsNames(DBonTable : integer) : shortstring;
function CreatePowerLawList(db : integer) : tStringList;
function ComputePowerBySlopeBins(db : integer) : integer;
procedure AddPredictedDTMslope(DBonTable : integer);

   {$IfDef IncludeCoastalDEMs}
      DEMIX_diluvium_dtms,DEMIX_delta_dtms,DEMIX_coastal_dtms : PathStr;  //used for inventories, when mixing comparison modes
      procedure CheckLowElevationAreas;
   {$EndIf}

   {$IfDef ExternalProgramsSaveCriteria}
      MD_out_ref_dir,MD_out_test_dir,
      wbt_out_ref_dir,wbt_out_test_dir,
      saga_out_ref_dir,saga_out_test_dir : PathStr;
   {$EndIf}

   {$IfDef IncludeVectorCriteria}
    //vector (channel network, ridges, valleys) comparisons
      Stream_valley_dir,
      ChannelMissesDir : PathStr;
       procedure ClassificationAgreement(Overwrite : boolean; AreasWanted : tstringlist = nil);
       procedure CompareChannelNetworks(Overwrite : boolean; Area : shortstring);
       procedure ChannelNetworkMissPercentages(Overwrite : boolean; AreasWanted : tstringlist = nil);
       procedure DEMIX_CreateGridsFromVectors(Overwrite : boolean);
   {$EndIf}

     {$IfDef DEMIX_SAGA_channels}
      //directories for channel criterion calculations, currently replaced with Python WbW creation
      DEMIX_test_DEMs_no_sink, DEMIX_ref_DEMs_no_sink,
      DEMIX_test_DEMs_channels, DEMIX_ref_DEMs_channels,
      DEMIX_test_DEMs_channel_grids, DEMIX_ref_DEMs_channel_grids : PathStr;

      procedure CreateChannelNetworkGridsFromVectors(Overwrite : boolean; AreasWanted : tstringlist = nil);
      procedure BatchRemoveSinksInDEMIX_DEMS(Overwrite : boolean; AreasWanted : tstringlist = nil);
      procedure BatchCreateVectorChannelNewtwork(Overwrite : boolean; AreasWanted : tstringlist = nil);
      procedure ChannelNetworkMapComparison(Overwrite : boolean; AreaName,TestDEMName : shortstring);
      procedure MultistepChannelNetworks(Overwrite : boolean);
      //procedure InventoryChannelDataByArea;
   {$EndIf}

   {$IfDef ExternalProgramFUV_SSIM} function SAGACreateDEMIX_LS_Grids(AreaName,aParam : shortstring; OpenMaps : boolean = false) : boolean; {$EndIf}

{$IfDef IncludeOldDEMIX_RefDEM_Create}
    //create reference DEMs
       procedure DEMIX_CreateReferenceDEMsFromSource(Overwrite : boolean; DataDirs : tStringList = Nil);
       procedure DEMIX_GDAL_Ref_DEM_datum_shift(Overwrite : boolean; DataDirs : tStringList = Nil);
       procedure DEMIX_Ref_DEM_full_chain(overwrite : boolean);
       procedure ShiftDEMsto_UTM_WGS84_EGM2008(Overwrite : boolean; DataDirs : tStringList = Nil);
       procedure DEMIX_MergeReferenceDEMs(Overwrite : boolean; DataDirs : tStringList = Nil);
       procedure CreateLandCoverGrids;
       procedure MoveReferenceDSMs;

    //create reference DEMs, non-3DEP
       procedure DEMIX_merge_source(Areas : tStringList = Nil);
       procedure DEMIX_CreateReferenceDEMs(Overwrite : boolean; ResampleMode : byte; Areas : tStringList = Nil);
       procedure DEMIXCreateHalfSecRefDEMs(AreaName : shortstring = '');
       procedure ResampleForDEMIXOneSecDEMs(Overwrite : boolean; CloseAfter : boolean; DEM : integer; OpenMap : boolean = false; OutPath : PathStr = ''; ResampleMode : byte = 1);
    //create test DEMs
       procedure DiluviumDTMforTestAreas(Overwrite : boolean; Areas : tStringList = Nil);
       procedure DeltaDTMforTestAreas(Overwrite : boolean; Areas : tStringList = Nil);
       procedure CoastalDTMforTestAreas(Overwrite : boolean; Areas : tStringList = Nil);
       procedure CreateDEMIXTestAreaDEMs(Overwrite : boolean);
       procedure AllHallucinatingDTMsforCoastalAreas(Overwrite : boolean);

       procedure TilesInEachElevRangeForTestAreas;
       procedure MaskWaterInReferenceAndTestDEMs;
       procedure ComputeDEMIX_Summary_stats_DB(GeoTiles : boolean = true);
{$EndIf}


{$IfDef IncludeRetired}
   procedure FindBestReferenceDEM(db : integer; DEM : shortstring);
   procedure TiesByOpinions(DBonTable : integer);
   procedure ComputeDEMIX_Diff_Dist_tile_stats(Overwrite : boolean; AreasWanted : tStringList = nil);
{$EndIf}


function DEMIXcreationString(db : integer) : shortstring;
procedure GetToleranceForCriterion(Criterion : shortstring; var Tolerance : float64);


const //Demix Database types
  ddtNot = 0;
  ddtTileStats = 1;
  ddtMixedFUV = 11;
  ddtDiffDist = 12;
  ddtHRDEMcompare = 21;
  ddtHRDEMpowerlaw = 22;
  ddtHRDEMlinearfit = 23;
  ddtGDEMcompare = 31;
  ddtGDEMsloperes = 32;
  ddtGDEMpowerlaw = 33;
  ddtGDEMlinearfit = 34;

function CheckDEMIXdbType(db : integer; var ItsType : byte; WantedTypes : tByteSet; WhatFor : shortString = '') : boolean;
function ExpandDEMIXfieldName(Name : shortString) : shortstring;
function DEMIX_DTMtestrefdir(db : integer) : PathStr;
function DEMIX_DSMtestrefdir(db : integer) : PathStr;

function DEMsInDB(DB : integer) : tStringList;

implementation

uses
   Math,
   Nevadia_Main,
   DEMstat,Make_grid,PetImage,PetImage_form,new_petmar_movie,DEMdatabase,PetDButils,
   Geotiff, BaseMap, GDAL_tools, DEMIX_filter, DEMstringgrid,DEM_NLCD,
   DEMCoord,DEMMapf,DEMDef_routines,DEM_Manager,DEM_indexes,PetMath,
   MD_use_tools,
   DEMIX_control,DEMIX_graphs;

{$include demix_create_database.inc}

{$include demix_clusters.inc}

{$include demix_create_lsp_grids.inc}

{$include demix_inventory_check_dems.inc}

{$IfDef IncludeDEMIX_external_programs}
   {$include demix_external_program_derived_grids.inc}
{$EndIf}

{$IfDef IncludeOldDEMIX_RefDEM_Create}
   {$include demix_create_test_dems.inc}
{$EndIf}

{$IfDef IncludeVectorCriteria}
   {$include demix_channels.inc}
{$EndIf}

{$IfDef IncludeRetired}
   {$include demix_retired_crete_db.inc}
{$EndIf}


function DEMsInDB(DB : integer) : tStringList;
var
  i : integer;
  DEM : shortstring;
begin
   Result := tStringList.Create;
   for I := 1 to MaxDEMIXDEM do begin
      DEM := DEMIXshort[i];
      if GISdb[DB].MyData.FieldExists(DEM) then begin
         Result.Add(DEM);
      end;
   end;
end;


function DEMIX_DTMtestrefdir(db : integer) : PathStr;
begin
   Result := ExtractFilePath(GISdb[DB].DBFullName) + GISdb[DB].MyData.GetFieldByNameAsString('AREA')  + '\' + GISdb[DB].MyData.GetFieldByNameAsString('DTM_NAME') + '\';
end;

function DEMIX_DSMtestrefdir(db : integer) : PathStr;
begin
   Result := ExtractFilePath(GISdb[DB].DBFullName) + GISdb[DB].MyData.GetFieldByNameAsString('AREA')  + '\' + GISdb[DB].MyData.GetFieldByNameAsString('DSM_NAME') + '\';
end;


function ExpandDEMIXfieldName(Name : shortString) : shortstring;
var
   fName : PathStr;
   Table : tMyData;
begin
   Result := Name;
   fName := DEMIXSettingsDir + 'demix_expanded_field_names.dbf';
   if FileExists(fName) then begin
      Table := tMyData.Create(fName);
      Table.ApplyFilter('FIELD_NAME=' + QuotedStr(Name));
      if Table.RecordCount = 1 then begin
         Result := Table.GetFieldByNameAsString('EXPANDED');
      end;
      Table.Destroy;
   end;
end;


procedure GetToleranceForCriterion(Criterion : shortstring; var Tolerance : float64);
begin
  if (Criterion = 'ELEV_FUV') then Tolerance := 0.000100
  else if Criterion = 'ELEV_MAE' then Tolerance := 0.01
  else if Criterion = 'SLOPE_FUV' then Tolerance := 0.02
  else if Criterion = 'SLOPE_MAE' then Tolerance := 0.5
  else Tolerance := 0.0000001;
end;


function DEMIXcreationString(db : integer) : shortstring;
begin
   Result := 'DEMIX_DB_4.3_' + CurrentTimeForFileName(false);
end;



function CheckDEMIXdbType(db : integer; var ItsType : byte; WantedTypes : tByteset; WhatFor : shortString = '') : boolean;
begin
   if StrUtils.AnsiContainsText(GISdb[db].dbName,'tile_stats') then ItsType := ddtTileStats
   else if StrUtils.AnsiContainsText(GISdb[db].dbName,'mixed_fuv') then ItsType := ddtMixedFUV
   else if StrUtils.AnsiContainsText(GISdb[db].dbName,'diff_dist') then ItsType := ddtDiffDist
   else if StrUtils.AnsiContainsText(GISdb[db].dbName,'HRDEM') then begin
      if StrUtils.AnsiContainsText(GISdb[db].dbName,'DSM_DTM_compare') then ItsType := ddtHRDEMcompare
      else if StrUtils.AnsiContainsText(GISdb[db].dbName,'power_law') then ItsType := ddtHRDEMPowerLaw
      else if StrUtils.AnsiContainsText(GISdb[db].dbName,'linear') then ItsType := ddtHRDEMlinearFit;
   end
   else if StrUtils.AnsiContainsText(GISdb[db].dbName,'GDEM') then begin
      if StrUtils.AnsiContainsText(GISdb[db].dbName,'DSM_DTM_compare') then ItsType := ddtGDEMcompare
      else if StrUtils.AnsiContainsText(GISdb[db].dbName,'slope_resolution') then ItsType := ddtGDEMsloperes
      else if StrUtils.AnsiContainsText(GISdb[db].dbName,'linear_fit') then ItsType := ddtGDEMlinearfit
      else if StrUtils.AnsiContainsText(GISdb[db].dbName,'power_law') then ItsType := ddtGDEMpowerlaw;
   end
   else ItsType := ddtNot;
   Result := ItsType in WantedTypes;
   if (not Result) and (WhatFor <> '') then begin
      //this means that we are just disabling menu choices
      MessageToContinue(GISdb[db].dbName + ', DB file not appropriate for ' + WhatFor);
   end;
end;


function CommonTileStats(DBonTable : integer) : shortstring;
begin
     Result := RealToString(GISdb[DBonTable].MyData.GetFieldByNameAsFloat('AVG_SLOPE'),-8,-2) + ',' +
               RealToString(GISdb[DBonTable].MyData.GetFieldByNameAsFloat('BARREN_PC'),-8,-2) + ',' +
               RealToString(GISdb[DBonTable].MyData.GetFieldByNameAsFloat('FOREST_PC'),-8,-2);
end;

function CommonTileStatsNames(DBonTable : integer) : shortstring;
begin
    Result := 'AVG_SLOPE,BARREN_PC,FOREST_PC';
end;


function CountryColor(Country : shortstring) : tColor;
var
   OneTile : shortstring;
   theFields : tStringList;
   Table : tMyData;
   i : integer;
   fName : PathStr;
begin
   fName := DEMIXSettingsDir + 'country_colors.dbf';
   Table := tMyData.Create(fName);
   Table.ApplyFilter ('COUNTRY=' + QuotedStr(Copy(Country,1,2)));
   if Table.FiltRecsInDB <> 1 then begin
      Result := clBlack;
   end
   else begin
      Result := Table.TColorFromTable;
   end;
   Table.Destroy;
end;


function CreatePowerLawList(db : integer) : tStringList;
begin
   Result:= tStringList.Create;
   if GISdb[db].MyData.FieldExists('GRID_M') or ANSIcontainsText(GISdb[db].dbName,'HRDEM') then begin
      Result.Add('DSM');
      Result.Add('DTM');
   end
   else if GISdb[db].MyData.FieldExists('GRID_SEC') or ANSIcontainsText(GISdb[db].dbName,'GDEM') then begin
      Result.Add('COP');
      Result.Add('ALOS');
      Result.Add('FATHOM');
      Result.Add('REF_DTM');
      Result.Add('REF_DSM');
   end;
end;


function WGS_EGMdir(AreaName : shortstring) : PathStr;
begin
   Result := MDDef.DEMIX_BaseDir + AreaName + '\' + 'wgs_egm\';
end;

function SourceDir(AreaName : shortstring) : PathStr;
begin
   Result := MDDef.DEMIX_BaseDir + AreaName + '\' + 'wgs_egm\';
end;

function MergesDirFName(AreaName : shortstring) : PathStr;
begin
   Result := MDDef.DEMIX_BaseDir + AreaName + '\'  + 'wgs_egm\';
end;

function AreaDir(BaseDir : PathStr; AreaName : shortstring) : PathStr;
begin
   Result := BaseDir + AreaName + '\'  + 'wgs_egm\';
end;


function DEMIX_GetListOfAreas(StartDir : PathStr) : tStringList;
var
  i : integer;
  Area : shortstring;
begin
   Result := GetSubDirsInDirectory(StartDir);
   if (Result.Count = 0) then begin
      GetDOSPath('DEMIX base directory',StartDir);
      Result := GetSubDirsInDirectory(StartDir);
   end;
   for i := pred(Result.Count) downto 0 do begin
      Area := UpperCase(Result.Strings[i]);
      if (Copy(Area,1,3) = 'AA_') or (Copy(Area,1,3) = 'DB_') or (Area = 'SOURCE') or (Area = 'WGS_EGM') or (Area = 'MERGES') then Result.Delete(i);
   end;
   Result.Sort;
end;


function DEMIX_GetListOfPossibleAreas(StartingDir : PathStr; AreaName : shortstring) : tStringList;
var
   i : integer;
   sd : shortstring;
   AreaDir : PathStr;
begin
   AreaDir := StartingDir + AreaName + '\';
   Result := GetSubDirsInDirectory(AreaDir);
   {$IfDef DEMIXdirectories} WriteLineToDebugFile('DEMIX_GetListOfPossibleArea found=' + IntToStr(Result.Count) + ' in ' + AreaDir); {$EndIf};
   for I := pred(Result.Count) downto 0 do begin
      sd := UpperCase(Result.Strings[i]);
      if (Copy(sd,1,3) = 'AA_') or (Copy(sd,1,3) = 'DB_') or (sd = 'WGS_EGM') or (sd = 'SOURCE') or (sd = 'MERGES') then begin
         Result.Delete(i);
         {$IfDef DEMIXdirectories} WriteLineToDebugFile('******* delete: ' + sd); {$EndIf};
      end
      else begin
         {$IfDef DEMIXdirectories} WriteLineToDebugFile('Keep: ' + sd); {$EndIf};
      end;
   end;
   {$IfDef DEMIXdirectories} WriteLineToDebugFile('DEMIX_GetListOfPossibleArea cleaned=' + IntToStr(Result.Count) + ' in ' + AreaDir); {$EndIf};
end;


function DEMIX_GetListOfTileNamesInArea(StartingDir : PathStr; AreaName : shortstring) : tStringList;
var
  i : integer;
begin
   Result := DEMIX_GetListOfTileSubDirPathsInArea(StartingDir,AreaName);
   for i := pred(Result.Count) downto 0 do begin
      Result[i] := LastSubDir(Result[i]);
   end;

end;

function DEMIX_GetListOfTileSubDirPathsInArea(StartingDir : PathStr; AreaName : shortstring) : tStringList;
var
  i : integer;
  TiffsThere : tStringList;
  AreaDir,TileDir : PathStr;
begin
   Result := DEMIX_GetListOfPossibleAreas(StartingDir,AreaName);
   AreaDir := StartingDir + AreaName + '\';
   TiffsThere := tStringList.Create;
   for i := pred(Result.Count) downto 0 do begin
      TileDir := AreaDir + Result.Strings[i];
      Petmar.FindMatchingFiles(TileDir,'*.tif',TiffsThere,1);
      if (TiffsThere.Count = 0) then Result.Delete(i);
   end;
   TiffsThere.Destroy;
end;

(*
function DEMIX_TileNameFromSubDir(Tile : shortstring) : shortstring;
begin
   Result := StringReplace(Tile,RefTestStr,'',[rfReplaceAll, rfIgnoreCase]);
end;
*)

function DEMIX_GetListOfPossibleAreasPaths(StartingDir : PathStr; AreaName : shortstring) : tStringList;
var
  i : integer;
begin
   Result := DEMIX_GetListOfTileSubDirPathsInArea(StartingDir,AreaName);
   //for i := pred(Result.Count) downto 0 do begin
   //   Result.Strings[i] := DEMIX_TileNameFromSubDir(Result.Strings[i]);
   //end;
end;


function HRDEMresolutionFilter(db : integer) : shortstring;
begin
   if GISdb[db].MyData.FieldExists('GRID_M') then Result := ' AND GRID_M >=' + RealToString(MDDef.HRDEMminRes,-5,-2) + ' AND GRID_M <=' + RealToString(MDDef.HRDEMmaxRes,-5,-2)
   else Result := ' AND GRID_SEC >=' + RealToString(MDDef.GDEMminRes,-5,-2) + ' AND GRID_SEC <=' + RealToString(MDDef.GDEMmaxRes,-5,-2);
end;

function HRDEMresolutionFilterRange(db : integer) : shortstring;
begin
   if GISdb[db].MyData.FieldExists('GRID_M') then Result := RealToString(MDDef.HRDEMminRes,-5,-2) + ' to ' + RealToString(MDDef.HRDEMmaxRes,-5,-2)
   else Result := RealToString(MDDef.GDEMminRes,-5,-2) + '  to ' + RealToString(MDDef.GDEMmaxRes,-5,-2);
end;


function DEMIX_HRDEM_DB(db : integer) : boolean;
begin
   Result := GISdb[db].MyData.FieldExists('DTM_NAME') and GISdb[db].MyData.FieldExists('DSM_NAME') and GISdb[db].MyData.FieldExists('GRID_THIN') and GISdb[db].MyData.FieldExists('GRID_M');
end;


function DEMIX_GDEM_DB(db : integer) : boolean;
begin
   Result := GISdb[db].MyData.FieldExists('DTM_NAME') and GISdb[db].MyData.FieldExists('DSM_NAME') and GISdb[db].MyData.FieldExists('GRID_THIN') and GISdb[db].MyData.FieldExists('GRID_SEC') ;
end;


function TileNameGDEMorHRDEM(db : integer) : shortstring;
begin
    if GISdb[DB].MyData.FieldExists('DTM_NAME') then Result := 'DTM_NAME'
    else Result := 'DEMIX_TILE';
end;


function DEMIX_SpecialCaseRequiringMerge(AreaName : shortstring) : boolean;
var
   CountryDatums : PathStr;
   db : tMyData;
   Country : shortstring;
begin
   Result := false;
   CountryDatums := ProgramRootDir + 'national_datum_codes.dbf';
   if FileExists(CountryDatums) then begin
      Country := UpperCase(Copy(AreaName,1,3));
      db := tMyData.Create(CountryDatums);
      db.ApplyFilter('COUNTRY=' + QuotedStr(Country));
      if (db.FiltRecsInDB > 0) then begin
         Result := UpperCase(db.GetFieldByNameAsString('MERGE')) = 'Y';
      end
      else begin
         MessageToContinue('Country = ' + Country + '  Missing ' + CountryDatums);
      end;
      db.Destroy;
   end
   else begin
      MessageToContinue('Missing ' + CountryDatums);
   end;
end;


function GetVertHorizDatums(AreaName : shortstring; MergefName : PathStr; var HorizDatum,VertDatum,UTMzone : shortstring) : boolean;
var
   Country,Region : shortstring;
   CountryDatums : PathStr;
   db : tMyData;

           procedure ReadValues;
           begin
              VertDatum  := db.GetFieldByNameAsString('VERT_DATUM');
              HorizDatum := db.GetFieldByNameAsString('HORZ_DATUM');
              UTMzone    := db.GetFieldByNameAsString('UTM_ZONE');
           end;

begin
   {$IfDef RecordDatums} WriteLineToDebugFile('GetVertHorizDatums for ' + AreaName);  {$EndIf}
   Result := false;
   CountryDatums := ProgramRootDir + 'national_datum_codes.dbf';
   if FileExists(CountryDatums) then begin
      db := tMyData.Create(CountryDatums);
      Country := UpperCase(Copy(AreaName,1,3));
      db.ApplyFilter('COUNTRY=' + QuotedStr(Country));
      if (db.FiltRecsInDB > 0) then begin
         Result := true;
         ReadValues;
         if (db.FiltRecsInDB > 1) then begin
            db.Next;
            while not(db.eof) do begin
               Region := UpperCase(db.GetFieldByNameAsString('REGION'));
               if StrUtils.AnsiContainsText(AreaName,Region) then begin
                  ReadValues;
               end;
               db.Next;
            end;
         end;
         if (UTMzone = '') then UTMzone := AddDayMonthLeadingZero(Geotiff_UTMzone(MergefName))
      end
      else begin
         MessageToContinue('Missing country=' + Country + ' in ' + CountryDatums);
      end;
      db.Destroy;
   end
   else begin
      MessageToContinue('Missing db ' + CountryDatums);
   end;
   {$IfDef RecordDatums} WriteLineToDebugFile('GetVertHorizDatums out');  {$EndIf}
end;


function AreaWithMergingFiles(AreaName : shortstring) : boolean;
var
   CountryCode : shortstring;
begin
   CountryCode := UpperCase(copy(AreaName,1,3));
   Result := {(CountryCode = 'CH_') or} (CountryCode = 'FR_') or (CountryCode = 'NZ_') or (CountryCode = 'UK_');
end;


function ExtractKeyFilterName(fName : shortstring) : shortstring;
begin
   Result := StringReplace(fName, 'filters_', '',[rfIgnoreCase]);
   Result := StringReplace(Result, '.dbf', '',[rfIgnoreCase]);
end;


function ExpandFullFilterName(fName : shortstring) : PathStr;
begin
   Result := DEMIXsettingsDir + 'filters_' + fName + '.dbf';
end;


procedure LoadTwoDEMIXfilters(var ComboBox6,ComboBox7 : tComboBox);
var
   DEMIXFilters : tStringList;
   i : integer;
   Entry : shortstring;
begin
   DEMIXfilters := tStringList.Create;
   FindMatchingFiles(DEMIXsettingsDir,'filters_*.dbf',DEMIXFilters);
   if (DEMIXfilters.Count > 0) then begin
       for i := 0 to pred(DEMIXfilters.Count) do begin
          Entry := ExtractFileNameNoExt(DEMIXfilters.strings[i]);
          Entry := ExtractKeyFilterName(Entry);
          ComboBox6.Items.Add(Entry);
          ComboBox7.Items.Add(Entry);
       end;

       if FileExists(MDDef.DEMIX_filter1_fName) then ComboBox6.Text := ExtractKeyFilterName(ExtractFileNameNoExt(MDDef.DEMIX_filter1_fName))
       else begin
          ComboBox6.Text := ComboBox6.Items[0];
          MDDef.DEMIX_filter1_fName := ExpandFullFilterName(ComboBox6.Text);
       end;
       if FileExists(MDDef.DEMIX_filter2_fName) then ComboBox7.Text := ExtractKeyFilterName(ExtractFileNameNoExt(MDDef.DEMIX_filter2_fName))
       else begin
          ComboBox7.Text := ComboBox7.Items[pred(DEMIXfilters.Count)];
          MDDef.DEMIX_filter2_fName := ExpandFullFilterName(ComboBox7.Text);
       end;
   end
   else begin
      MessageToContinue('filter files missing');
   end;
   DEMIXFilters.Destroy;
end;


procedure RemoveInvalidCriterion(var sl : TStringList);
//{$Define TrackRemove}
var
   BadCriteria : tStringList;
   fName : PathStr;
   s : shortstring;
   i,bc : integer;
begin
   fName := DEMIXSettingsDir + 'invalid_criteria.txt';
   if FileExists(fName) then begin
      {$IfDef TrackRemove} WriteLineToDebugFile('Enter RemoveInvalidCriterion'); WriteStringListToDebugFile(sl); {$EndIf}
      BadCriteria := tStringList.Create;
      BadCriteria.LoadFromFile(fName);
      for I := pred(sl.count) downto 0 do begin
          s := UpperCase(sl.strings[i]);
          bc := BadCriteria.IndexOf(s);
          if (bc <> -1) then begin
             {$IfDef TrackRemove} WriteLineToDebugFile('Removed=' + sl.strings[i]);  {$EndIf}
             sl.Delete(i);
          end;
      end;
      BadCriteria.Destroy;
      {$IfDef TrackRemove} WriteLineToDebugFile('Exit RemoveInvalidCriterion'); WriteStringListToDebugFile(sl); {$EndIf}
   end;
end;


function GeneralizeReferenceName(Name : shortstring) : shortstring;
begin
   Result := StringReplace(Name, '_cop', '',[rfIgnoreCase]);
   Result := StringReplace(Result, '_srtm', '',[rfIgnoreCase]);
   Result := StringReplace(Result, '_alos', '',[rfIgnoreCase]);
end;


function RemoveCountryFromTileName(Tile : shortString) : shortstring;
begin
   Result := Tile;
   if (Result[3] = '_') then begin
      Delete(Result,1,3);
   end;
end;


function RemoveAreaFromTileName(Area,Tile : shortString) : shortstring;
begin
   Result := Tile;
   Delete(Result,1,succ(Length(Area)));
end;


function DSMandDTMtileNameMatch(DSMname,DTMname : shortString) : boolean;

    procedure CommonActions(var Name : shortstring);
    begin
       Name := UpperCase(Name);
       name := StringReplace(name,'_','',[rfReplaceAll, rfIgnoreCase]);
       name := StringReplace(name,'-','',[rfReplaceAll, rfIgnoreCase]);
       if Copy(Name,1,2) = 'UK' then begin
          name := StringReplace(name,'NW','',[rfReplaceAll, rfIgnoreCase]);
          name := StringReplace(name,'NE','',[rfReplaceAll, rfIgnoreCase]);
          name := StringReplace(name,'SE','',[rfReplaceAll, rfIgnoreCase]);
          name := StringReplace(name,'SW','',[rfReplaceAll, rfIgnoreCase]);
          name := StringReplace(name,'FZ','',[rfReplaceAll, rfIgnoreCase]);
       end;
       if (Copy(Name,1,2) = 'ES') or  (Copy(Name,1,2) = 'IC')  then begin
          name := StringReplace(name,'PM2','',[rfReplaceAll, rfIgnoreCase]);
          name := StringReplace(name,'COB2','',[rfReplaceAll, rfIgnoreCase]);
          name := StringReplace(name,'HU','H',[rfReplaceAll, rfIgnoreCase]);
       end;
    end;


begin
    CommonActions(DSMname);
    DSMname := StringReplace(DSMname,'DSM','',[rfReplaceAll, rfIgnoreCase]);
    DSMname := StringReplace(DSMname,'MDS','',[rfReplaceAll, rfIgnoreCase]);
    DSMname := StringReplace(DSMname,'MNS','',[rfReplaceAll, rfIgnoreCase]);
    DSMname := StringReplace(DSMname,'DOM','',[rfReplaceAll, rfIgnoreCase]);
    DSMname := StringReplace(DSMname,'SURFACE3D','',[rfReplaceAll, rfIgnoreCase]);

    CommonActions(DTMname);
    DTMname := StringReplace(DTMname,'DTM','',[rfReplaceAll, rfIgnoreCase]);
    DTMname := StringReplace(DTMname,'MDT','',[rfReplaceAll, rfIgnoreCase]);
    DTMname := StringReplace(DTMname,'MNT','',[rfReplaceAll, rfIgnoreCase]);
    DTMname := StringReplace(DTMname,'ALTI3D','',[rfReplaceAll, rfIgnoreCase]);
    Result := DSMname = DTMname;
    //if not Result then WriteLineToDebugFile(DSMname + '   ' + DTMName);
end {function DSMandDTMtileNameMatch};


function IdentifyDEMIXtileAsDTMorDSM(Tile : shortString) : shortstring;
var
   Country : shortstring;
begin
   Result := '';
   Tile := UpperCase(Tile);
   Country := Copy(Tile,1,3);
   if (Tile[3] <> '_') or (Country = 'US_') then begin
      Result := 'DTM';
   end
   else if ANSIcontainsStr(Tile,'DSM') or ANSIcontainsStr(Tile,'MDS') or ANSIcontainsStr(Tile,'MNS') or ANSIcontainsStr(Tile,'DOM') or ANSIcontainsStr(Tile,'SURFACE3D')  then begin
     Result := 'DSM'
   end
   else if ANSIcontainsStr(Tile,'DTM') or ANSIcontainsStr(Tile,'MDT') or ANSIcontainsStr(Tile,'MNT') or ANSIcontainsStr(Tile,'ALTI3D') then begin
      Result := 'DTM';
   end;
end;


function GetDSMandDTMTileNamesFromLatLong(DBonTable : integer; Lat,Long : float64; var DTMName,DSMName : PathStr): boolean;
//DB will be filtered with the records close to the first one
var
   TStr : shortstring;
   Found : integer;
   Tolerance : float32;
begin
    if GISdb[DBonTable].MyData.FieldExists('CRITERION') then TStr := 'CRITERION=' + QuotedStr('SLOPE') + ' AND ' else TStr := '';
    Tolerance := 0.15;
    repeat
       GISdb[DBonTable].ApplyGISFilter(TStr + PointVeryCloseGeoFilter('LAT','LONG',Lat,Long,Tolerance));
       Tolerance := Tolerance - 0.005;
       Found := GISdb[DBonTable].MyData.FiltRecsInDB;
    until (Found <= 2) or (Tolerance < 0.005);
    DSMname := '';
    DTMName := '';
    Result := false;
    TStr := UpperCase(GISdb[DBonTable].MyData.GetFieldByNameAsString('DEMIX_TILE'));
    if (Found = 2) then begin
       if IdentifyDEMIXtileAsDTMorDSM(TStr) = 'DSM' then DSMName := TStr else DTMName := TStr;
       GISdb[DBonTable].MyData.Next;
       TStr := UpperCase(GISdb[DBonTable].MyData.GetFieldByNameAsString('DEMIX_TILE'));
       if IdentifyDEMIXtileAsDTMorDSM(TStr) = 'DSM' then DSMName := TStr else DTMName := TStr;
       Result := (DSMname <> '') and (DTMname <> '');
    end
    else begin
        {$IfDef RecordDSM_DTMpairs}
            TStr := ' matches for ' + TStr + ' with ' + GISdb[DBonTable].MyData.Filter;
            if (Found = 1) then begin
               WriteLineToDebugFile('No' + TStr);
            end
            else if (Found > 2) then begin
                WriteLineToDebugFile('Too many' + TStr + '  n=' + IntToStr(GISdb[DBonTable].MyData.FiltRecsInDB));
                GISdb[DBonTable].MyData.First;
                while not GISdb[DBonTable].MyData.eof do begin
                   WriteLineToDebugFile('    ' + GISdb[DBonTable].MyData.GetFieldByNameAsString('DEMIX_TILE'));
                   GISdb[DBonTable].MyData.Next;
                end;
            end;
        {$EndIf}
    end;
end;


function GetDSMandDTMFileNamesFromLatLong(DBonTable : integer; Lat,Long : float64; var DTMName,DSMName : PathStr): boolean;

   function TileName : ShortString;
   begin
     TileName := UpperCase(GISdb[DBonTable].MyData.GetFieldByNameAsString('DEMIX_TILE'));
   end;

begin
  GISdb[DBonTable].ApplyGISFilter('CRITERION=' + QuotedStr('SLOPE') + ' AND ' + PointVeryCloseGeoFilter('LAT','LONG',Lat,Long,0.01));
  if (GISdb[DBonTable].MyData.FiltRecsInDB = 2) then begin
     DSMName := ExtractFilePath(GISdb[DBonTable].DBFullName) + UpperCase(GISdb[DBonTable].MyData.GetFieldByNameAsString('AREA')) + '\source\' + TileName + '.tif';
     GISdb[DBonTable].MyData.Next;
     DTMName := ExtractFilePath(GISdb[DBonTable].DBFullName) + UpperCase(GISdb[DBonTable].MyData.GetFieldByNameAsString('AREA')) + '\source\' + TileName + '.tif';
     Result := FileExists(DSMName) and FileExists(DTMName);
  end
  else Result := false;
end;


function InsureFUVinLSPname(aName : shortstring) : shortstring;
begin
    if StrUtils.AnsiContainsText(aName,'_FUV') then Result := aName
    else Result := aName + '_FUV';
end;

function NoSuffixCriterion(Criterion : shortstring) : shortstring;
begin
   Result := StringReplace(Criterion,'_FUV','',[rfIgnoreCase]);
end;


function TileCharacteristicsInDB(DB : integer) : boolean;
begin
   Result := GISdb[DB].MyData.FieldExists('BARREN_PC') and GISdb[DB].MyData.FieldExists('AVG_SLOPE');
   if (not Result) then begin
     if AnswerIsYes('Add tile characteristics missing in ' + GISdb[db].dbName) then begin
        AddTileCharacteristicsToDB(DB);
        Result := GISdb[DB].MyData.FieldExists('BARREN_PC') and GISdb[DB].MyData.FieldExists('AVG_SLOPE');
     end;
   end;
end;


procedure TrackCriteriaList(UseLSPs : tStringList; Where : shortstring);
begin
   WriteLineToDebugFile(Where);
   WriteStringListToDebugFile(UseLSPs,true);
end;


function ContinueExperimentalDEMIX : boolean;
begin
   Result := AnswerIsYes('This option is experimental and not tested recently; Continue');
end;


procedure ImportLandParamFilters(fName : PathStr; var GeomorphFilters,Labels : tStringList);
var
   Table : tMyData;
begin
   GeomorphFilters := tStringList.Create;
   Labels := tStringList.Create;
   Table := tMyData.Create(fName);
   while not Table.Eof do begin
      GeomorphFilters.Add(Table.GetFieldByNameAsString('FILTER'));
      Labels.Add(Table.GetFieldByNameAsString('LABEL'));
      Table.Next;
   end;
   Table.Destroy;
end;


procedure ImportLandParamFiltersLong(fName : PathStr; var GeomorphFilters,Labels,Lowers,Uppers : tStringList);
//includes upper and lower cut points when they will be used
var
   Table : tMyData;
begin
   GeomorphFilters := tStringList.Create;
   Labels := tStringList.Create;
   Lowers := tStringList.Create;
   Uppers := tStringList.Create;
   Table := tMyData.Create(fName);
   while not Table.Eof do begin
      GeomorphFilters.Add(Table.GetFieldByNameAsString('FILTER'));
      Labels.Add(Table.GetFieldByNameAsString('LABEL'));
      Lowers.Add(Table.GetFieldByNameAsString('LOWER'));
      Uppers.Add(Table.GetFieldByNameAsString('UPPER'));
      Table.Next;
   end;
   Table.Destroy;
end;


procedure MakeLandParamFilters(LandParam : shortstring; var GeomorphFilters,Labels : tStringList; BinSize : integer = 0);
var
   i,LowBin,HighBinBase,Value : integer;
begin
   Labels := tStringList.Create;
   GeomorphFilters := tStringList.Create;
   if LandParam = 'AVG_SLOPE' then begin
      LowBin := 5;
      if BinSize = 0 then BinSize := 5;
      HighBinBase := 70;
   end
   else if LandParam = 'AVG_ROUGH' then begin
      LowBin := 2;
      if BinSize = 0 then BinSize := 2;
      HighBinBase := 18;
   end
   else if LandParam = 'URBAN_PC' then begin
      LowBin := 5;
      if BinSize = 0 then BinSize := 5;
      HighBinBase := 40;
   end
   else begin
      LowBin := 10;
      if BinSize = 0 then BinSize := 10;
      HighBinBase := 90;
   end;
  Labels.Add('All tiles');
  Labels.Add(LandParam + '<' + IntToStr(LowBin) + '%');
  GeomorphFilters.Add('');
  GeomorphFilters.Add(LandParam + '<' + IntToStr(LowBin));
  Value := LowBin;
  while Value <= HighBinBase do begin
     GeomorphFilters.Add(LandParam + '>=' + IntToStr(Value) + ' AND ' + LandParam + '<' + IntToStr(Value + BinSize));
     Labels.Add(LandParam + ' ' + IntToStr(Value) + '-' + IntToStr(Value + BinSize)+ '%');
     Value := Value + BinSize;
  end;
  if (Value < 100) then begin
     GeomorphFilters.Add(LandParam + '>' + IntToStr(Value));
     Labels.Add(LandParam + '>' + IntToStr(Value) + '%');
  end;
  {$IfDef RecordDEMIXFilters} WriteLineToDebugFile('Labels'); WriteStringListToDebugFile(Labels); WriteLineToDebugFile('GeomorphFilters'); WriteStringListToDebugFile(GeomorphFilters);  {$EndIf}
end;


function ID_DEMIX_DB_type(db : integer) : byte;
var
   Criteria : tStringList;

   function FindPartialMatch(Key : shortString) : boolean;
   var
     Crit : shortstring;
     i : integer;
   begin
      Result := false;
      for i := 0 to pred(Criteria.Count) do begin
         Crit := UpperCase(Criteria.Strings[i]);
         if StrUtils.AnsiContainsText(Crit,Key) then begin
            Result := true;
            exit;
         end;
      end;

   end;

begin
   Result := ddbUndefined;
   if ValidDB(db) and GISdb[db].MyData.FieldExists('CRITERION') then begin
     Criteria := GISdb[db].MyData.ListUniqueEntriesInDB('CRITERION');
     if FindPartialMatch('LE90') and FindPartialMatch('MAE') then Result := ddbDiffDist
     else if FindPartialMatch('FUV') then Result := ddbFUV
     else if FindPartialMatch('SSIM') then Result := ddbSSIM;
     Criteria.Destroy;
   end;
end;


procedure FilterTableForDEMIXevaluation(DBonTable,Value : integer; anOperator : shortString = '<=');
var
   i : integer;
   aFilter : shortstring;
   theFields : tStringList;

       procedure CheckFieldForFilter(fName : shortstring);
       begin
          if GISdb[DBonTable].MyData.FieldExists(fName) then begin
             if (length(aFilter) > 0) then aFilter := aFilter + ' OR ';
             aFilter := aFilter + fname + anOperator + IntToStr(Value);
          end;
       end;

begin
   aFilter := '';
   for i := 1 to MaxDEMIXDEM do begin
      CheckFieldForFilter(DEMIXshort[i]);
   end;

   if (length(aFilter) = 0) or StrUtils.AnsiContainsText(UpperCase(GISdb[DBonTable].dbName),'TRANSPOSE') then begin
      theFields := GISdb[DBonTable].MyData.FieldsInDataBase;
      for I := 0 to pred(theFields.Count) do begin
         if StrUtils.AnsiContainsText(theFields.Strings[i],'FUV') or StrUtils.AnsiContainsText(theFields.Strings[i],'SSIM') then begin
            CheckFieldForFilter(theFields.Strings[i]);
         end;
      end;
   end;
   if (length(aFilter) > 0) then GISdb[DBonTable].ApplyGISFilter(aFilter)
   else MessageToContinue('No DEMIX evaluation fields in DB');
end;


function IsDEMIX_signedCriterion(Criterion : shortstring) : boolean;
begin
   Result := StrUtils.AnsiContainsText(Criterion,'_MEAN') or StrUtils.AnsiContainsText(Criterion,'_MED');
end;


function AreDEMIXscoresInDB(db : integer) : boolean;
var
   i : integer;
begin
   Result := true;
   for I := 1 to NumDEMIXtestDEM do begin
      if not GISdb[db].MyData.FieldExists(DEMIXShort[i] + '_SCR') then begin
         Result := false;
         exit;
      end;
   end;
end;



initialization
finalization

end.


