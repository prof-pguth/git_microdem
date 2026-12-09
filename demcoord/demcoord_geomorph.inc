{^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^^}
{ Part of MICRODEM GIS Program           }
{ PETMAR Trilobite Breeding Ranch        }
{ Released under the MIT Licences        }
{ Copyright (c) 1986-2026 Peter L. Guth  }
{----------------------------------------}
{ include file for demcoord              }
{________________________________________}



function ComputeLSQCurvature(DEM,CurveType,x,y : integer; var Curvature : float32) : boolean; {$IfDef CurvatureInline} inline; {$EndIf}
//https://github.com/xiceph/physical-geomorphometry-tools/blob/main/lsp-calculator/PARAMETERS.md
var
   SA : tSlopeAspectRec;

         {$IfDef IlichEquations}
            function LSQ1(SA : tSlopeAspectRec) : float64; inline;
            begin
               Result := sqr(SA.d) + sqr(SA.e);
            end;

            function LSQ2(SA : tSlopeAspectRec) : float64; inline;
            begin
               Result := 1 + sqr(SA.d) + sqr(SA.e);
            end;

            function LSQ3(SA : tSlopeAspectRec) : float64; inline;
            begin
               Result := Math.Power(LSQ2(SA),1.5);
            end;
         {$EndIf}

         function Denominator1(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := (sqr(SA.zx) + sqr(SA.zy)) * sqrt(1 + sqr(SA.zx) + sqr(SA.zy));
         end;

         function Denominator2(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := sqrt( Math.Power(sqr(SA.zx) + sqr(SA.zy), 3) ) ;
         end;

         function SquareOnePlusSquares(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := Math.Power(1 + sqr(SA.zx) + sqr(SA.zy),3);
         end;

         function CubeOnePlusSquares(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := Math.Power(1 + sqr(SA.zx) + sqr(SA.zy),3);
         end;

         function Part0MinMax(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := (1 + sqr(SA.zy) * SA.zxx) - (2 * SA.zxy * SA.zy * SA.zx) + (1 + sqr(SA.zx) * SA.zyy);
         end;

         function Part1MinMax(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := Part0MinMax(SA) / ( 2 * sqrt(CubeOnePlusSquares(SA)));
         end;

         function Part2MinMax(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := sqrt(sqr(Part1MinMax(SA)) - (SA.zxx * SA.zyy - sqr(SA.zxy) / SquareOnePlusSquares(SA)));
         end;

         function MaxCurve(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := -Part1MinMax(SA) + Part2MinMax(SA);
         end;

         function MinCurve(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := -Part1MinMax(SA) - Part2MinMax(SA);
         end;

         function A(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := sqr(SA.zxy) - SA.zxx * SA.zyy;
         end;

         function B(SA : tSlopeAspectRec) : float64; inline;
         begin
            with SA do Result := 2 * zx * (zxxy * zy + A(SA)) - zxxx * sqr(zy) - zxyy * sqr(zx);
         end;

         function C(SA : tSlopeAspectRec) : float64; inline;
         begin
            with SA do Result := 2 * zy * (zxyy * zy + A(SA)) - zxxy * sqr(zy) - zxxx - zyyy * sqr(zx);
         end;

         function D(SA : tSlopeAspectRec) : float64; inline;
         begin
            with SA do Result := zxy * (zxx + zyy);
         end;

         function E(SA : tSlopeAspectRec) : float64; inline;
         begin
             with SA do Result := -2 * (zx * (zxxy * zy + sqr(zxy) + sqr(zxx)) + D(SA) * zy) - zxxx * sqr(zx) - zxyy * sqr(zy);
         end;

         function F(SA : tSlopeAspectRec) : float64; inline;
         begin
            with SA do Result := -2 * (zy * (zxyy * zx + sqr(zxy) + sqr(zyy)) + D(SA) * zx) - zyyy * sqr(zy) - zxxy * sqr(zx);
         end;

         function G(SA : tSlopeAspectRec) : float64; inline;
         begin
            with SA do Result := sqr(zy) - sqr(zx);
         end;

         function H(SA : tSlopeAspectRec) : float64; inline;
         begin
            with SA do Result := zxx - zyy;
         end;

         function I(SA : tSlopeAspectRec) : float64; inline;
         begin
            with SA do Result := zxxy * G(SA) + 2 * zxy * (zxy * zy - zxx * zx) + (zxx * zy + zxy * zx) * H(SA) + zx * zy * ( zxxx - zyyy);
         end;

         function J(SA : tSlopeAspectRec) : float64; inline;
         begin
            with SA do Result := zxyy * G(SA) + 2 * zxy * (zyy * zy - zxy * zx) + (zxy * zy + zyy * zx) * H(SA) + zx * zy * ( zxxy - zyyy);
         end;

         function K(SA : tSlopeAspectRec) : float64; inline;
         begin
             with SA do Result := 2 * zxy * zx * zy - zxx *sqr(zy) - zyy * sqr(zx);
         end;

         function L(SA : tSlopeAspectRec) : float64; inline;
         begin
            with SA do Result := -sqr(zx) * zxx - 2 * zxy *zx * zy - sqr(zy) - zyy;
         end;

         function M(SA : tSlopeAspectRec) : float64; inline;
         begin
            with SA do Result := sqr(zx) + sqr(zy);
         end;

         function N(SA : tSlopeAspectRec) : float64; inline;
         begin
             with SA do Result := zxx * zx + zxy * zy;
         end;

         function O(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := SA.zyy * SA.zy + SA.zxy * SA.zx;
         end;

         function P(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := 1 + M(SA);
         end;

         function R(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := SA.zx * SA.zy * H(SA) + SA.zxy * G(SA);
         end;

         function kns_profile(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := -(SA.zxx * sqr(SA.zx) + 2 * SA.zxy * SA.zx * SA.zy + SA.zyy * sqr(SA.zy) ) / Denominator1(SA);
         end;

         function knc_tangential(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := -(SA.zxx * sqr(SA.zy) - 2 * SA.zxy * SA.zx * SA.zy + SA.zyy * sqr(SA.zx) ) / Denominator1(SA);
         end;

         function tc_contour_torsion(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := (SA.zx * SA.zy * (SA.zxx - SA.zyy) - SA.zxy * sqr(SA.zx) * sqr(SA.zy) ) / Denominator1(SA);
         end;

         function k_gaussian(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := knc_tangential(SA) * kns_profile(SA) - sqr(tc_contour_torsion(SA));
         end;

         function k_mean(SA : tSlopeAspectRec) : float64; inline;
         begin
            Result := 0.5 * (kns_profile(SA) + knc_tangential(SA));
         end;

begin
//https://github.com/xiceph/physical-geomorphometry-tools/blob/main/lsp-calculator/src/lsp.rs
   Result := DEMGlb[DEM].GetSlopeAndAspect(MDDef.CurveCompute,x,y,SA,false,true);
   if Result then begin
      {$IfDef IlichEquations}
        if (MDDef.SlopeAlgorithm = smLSQ) then begin
           case CurveType of
              1 : Curvature := -2 * (a * sqr(d) + c * d * e + b * sqr(e)) / (LSQ1(SA) * LSQ3(SA)) ;      //Profile
              2 : Curvature :=  0;                                                                               //Tangential, not yet coded
              3 : Curvature := -2 * (a * sqr(e) - c * d * e + b * sqr(d)) / (LSQ1(SA) * sqrt(LSQ2(SA))); //Plan
              4 : Curvature :=  0;                                                                               //flow line, not yet coded
              5 : Curvature := (2 * d * (a - b) - c * (sqr(d) - sqr(e))) / (LSQ1(SA) * LSQ2(SA));        //contour torsion
           end;
        end;
      {$EndIf}

       case CurveType of
           eucurv_kns : Curvature := kns_profile(SA);   //Profile
           eucurv_knc : Curvature := knc_tangential(SA);    //Tangential
           eucurv_kpc : Curvature := -(SA.zxx * sqr(SA.zy) - 2 * SA.zxy * SA.zx * SA.zy + SA.zyy * sqr(SA.zy) ) / Denominator2(SA);    //Plan
           eucurv_kps : Curvature := (SA.zx * SA.zy * (SA.zxx - SA.zyy) - SA.zxy * (sqr(SA.zx) - sqr(SA.zy) ) ) / Denominator2(SA);    //flow line
           eucurv_tc  : Curvature := tc_contour_torsion(SA);                                                                           //contour torsion
           eucurv_k_max : Curvature := MaxCurve(SA);                                                                                   //maximal curvature, kmax
           eucurv_k_min : Curvature := MinCurve(SA);                                                                                   //minimal curvature, kmin
           eucurv_k : Curvature := k_gaussian(SA);                                                                                     //Gaussian
           eucurv_k_mean : Curvature := 0.5 * (kns_profile(SA) + knc_tangential(SA));                                                  //Mean
           eucurv_kc : Curvature := sqrt(2 * sqr(k_mean(SA)) - k_gaussian(SA));                                                        //Casorati
           eucurv_kncc : Curvature := (SA.zy * (B(SA) * M(SA) * P(SA) - K(SA) * (2 * N(SA) * P(SA) + M(SA) * N(SA))) -
                              SA.zx * (C(SA) * M(SA) * P(SA) - K(SA) * (2 * O(SA) * P(SA) + M(SA) * O(SA))) )  /
                              (Math.Power(P(SA),1.5) * Math.Power(M(SA),2.5));
           eucurv_kncs : Curvature := (SA.zx * (-B(SA) * M(SA) * P(SA) + K(SA) * (2 * N(SA) * P(SA) + M(SA) * N(SA))) -
                              SA.zy * (C(SA) * M(SA) * P(SA) - K(SA) * (2 * O(SA) * P(SA) + M(SA) * O(SA))) )  /
                              (Math.Power(P(SA),1.5) * Math.Power(M(SA),2.5));
           eucurv_knss : Curvature := (P(SA) * (SA.zx * (2 * L(SA) * N(SA) - E(SA) * M(SA)) - SA.zy * ( F(SA) * M(SA) - 2 * L(SA) * O(SA) )) +
                                 3 * L(SA) * M(SA) * (SA.zy * O(SA) + SA.zx * N(SA) ) / (Math.Power(P(SA),2.5) * Math.Power(M(SA),2.5)));
       end;
    end;
end;


function tDEMDataSet.RoughnessFromSlopeSTD(x,y,Radius : integer; var Roughness : float32) : boolean;
const
   MaxPoints = 51 * 51;
var
   i,j : integer;
   MomentVar : tMomentVar;
   SlopeAsp : tSlopeAspectRec;
   sl : array[1..MaxPoints] of float32;
begin
   if (Radius * Radius <= MaxPoints) then begin
      MomentVar.Npts := 0;
      Radius := Radius div 2;
      for I := -Radius to Radius do begin
         for J := -Radius to Radius do begin
            if QuickEvansSlopeAndAspect(x+i,y+j,SlopeAsp) then begin
               inc(MomentVar.Npts);
               sl[MomentVar.Npts] := SlopeAsp.SlopePercent;
            end;
         end;
      end;
      Result := (MomentVar.NPts > 5);
      if Result then begin
         moment(sl,MomentVar,msAfterStdDev);
         Roughness := MomentVar.std_dev;
      end;
   end;
end;


function IsPit(var SlopeAsp : tSlopeAspectRec) : boolean; inline;
begin
   Result := (SlopeAsp.z < SlopeAsp.zne) and (SlopeAsp.z < SlopeAsp.znw) and (SlopeAsp.z < SlopeAsp.zn) and (SlopeAsp.z < SlopeAsp.ze) and
         (SlopeAsp.z < SlopeAsp.zw) and (SlopeAsp.z < SlopeAsp.zse) and (SlopeAsp.z < SlopeAsp.zsw) and (SlopeAsp.z < SlopeAsp.zs);
end;


function tDEMDataSet.QuickEvansSlopeAndAspect(Col,Row : integer; var SlopeAsp : tSlopeAspectRec) : boolean;

         procedure GetAspect(var SlopeAsp : tSlopeAspectRec); {$IfDef NoCoordInline} {$Else} inline; {$EndIf}
         begin
            if (abs(SlopeAsp.zx) < 0.001) and (abs(SlopeAsp.zy) < 0.001) then begin
               //flat pixel where aspect is undefined
               SlopeAsp.AspectDirTrue := MaxSmallInt;
               SlopeAsp.AspectDirGrid := MaxSmallInt;
            end
            else begin
               SlopeAsp.AspectDirGrid := CompassAngleInRangeFloat32(Math.ArcTan2(-SlopeAsp.zy,-SlopeAsp.zx) / DegToRad);
               SlopeAsp.AspectDirTrue := CompassAngleInRangeFloat32(SlopeAsp.AspectDirGrid + SlopeAsp.GridTrueAngle);
            end;
         end;

var
   Lat,Long : float64;
begin
   Result := false;
   SlopeAsp.AspectDirTrue := 0;
   SlopeAsp.Slope := 0;
   if SurroundedPointElevs(Col,Row,SlopeAsp.znw,SlopeAsp.zw,SlopeAsp.zsw,SlopeAsp.zn,SlopeAsp.z,SlopeAsp.zs,SlopeAsp.zne,SlopeAsp.ze,SlopeAsp.zse,1) then begin
      PixelSpacingAndRotation(Col,Row,Lat,Long,SlopeAsp.dx,SlopeAsp.dy,SlopeAsp.GridTrueAngle,MDDef.QuickSlopeSpacings);
      Result := true;
      with SlopeAsp do begin
         // first order partial derivatives
         zx := (+zne+ze+zse-znw-zw-zsw) / (6 * dx);
         zy := (+znw+zn+zne-zsw-zs-zse) / (6 * dy);
      end;
      SlopeAsp.Slope := sqrt(sqr(SlopeAsp.zx) + sqr(SlopeAsp.zy));
      SlopeAsp.SlopePercent := 100 * SlopeAsp.Slope;
      SlopeAsp.SlopeDegree := ArcTan(SlopeAsp.Slope) / DegToRad;
      GetAspect(SlopeAsp);
   end;
end {proc GetSlopeAndAspect};


//var
   //aMethod : shortstring;


function tDEMDataSet.GetSlopeAndAspect(HowCompute : tSlopeCurveCompute; Col,Row : integer; var SlopeAsp : tSlopeAspectRec; NeedAspect : boolean = true; NeedSecondOrder : boolean = false) : boolean;
var
   //Ring2 : tSlopeAspectRec;
   Lat,Long : float64;

         procedure GetAspect(var SlopeAsp : tSlopeAspectRec); {$IfDef NoCoordInline} {$Else} inline; {$EndIf}
         // the tSlopeAspectRec structure includes variables for aspect computation
         //    inputs
         //       partial derivatives zx and zy
         //       GridTrueAngle, difference between grid and true north, positive or negative, computed once for the DEM
         //    outputs
         //       AspectDirGrid, geographic convention in coordinates of map projection grid north
         //       AspectDirTrue, true north coordinates
         //       Dir, a code for the 8 principal cardinal directions plus pits and flats where aspect is problematical
         // this procedure, and the external functions it calls, are coded inline for faster performance

         begin
            if (abs(SlopeAsp.zx) < 0.001) and (abs(SlopeAsp.zy) < 0.001) then begin
               //flat pixel where aspect is undefined
               SlopeAsp.AspectDirTrue := MaxSmallInt;
               SlopeAsp.AspectDirGrid := MaxSmallInt;
               SlopeAsp.Dir := cdFlat;
            end
            else begin
               //atan2 or ArcTan2 function returns results in all 4 quadrant, instead of 2 for the regular tangent
               //   atan2 takes two arguments
               //   standard math convention puts 0 on the x axis (east) and angles increases counterclockwise
               //   GIS uses geographic conventions, where 0 is on the y axis (north), and angles increase clockwise
               //   generally returns in range -180 to 180
               //   returns radians, and all our interactions with users want degrees
               //   check the order in which you atan2 function requests the arguments which varies by program
               //   Delphi wants atan2(y,x) which is rise/run to return math convention; some other languages like Excel want atan2(x,y)
               //   In Delphi flipping to atan2(x,y) returns geographic convention
               //this gets uphill direction, so add 180 for downhill direction
               //insure result in range of 0-360, adding or subtracting 360
               //aspect in terms of the map project grid coordinates

               SlopeAsp.AspectDirGrid := CompassAngleInRangeFloat32(Math.ArcTan2(-SlopeAsp.zx,-SlopeAsp.zy) / DegToRad);

                //to get aspect in true north, add grid true angle
                //   this is not needed for geographic grids, where grid north and true north coincide
                //   for grids like UTM, near the equator or away from the edges of the UTM zone, this makes a small difference
                //   for some cases the difference between grid and true north can be significant
                //      extreme UTM locations like Norway
                //      conic projections over large area (e.g. USGS 5 m in Alaske, EU-DEM)
                //      projections like continental Equi7
                //insure result in range of 0-360, adding or subtracting 360
               SlopeAsp.AspectDirTrue := CompassAngleInRangeFloat32(SlopeAsp.AspectDirGrid + SlopeAsp.GridTrueAngle);

               if IsPit(SlopeAsp) then begin
                  SlopeAsp.Dir := cdPit;
               end
               else begin
                  SlopeAsp.Dir := AspectDir8FromAspect(SlopeAsp.AspectDirTrue);
               end;
            end;
         end {procedure GetAspect};

      procedure ComputeTrendSurfaceForSlopeAspect(var SlopeAsp : tSlopeAspectRec);
      {from a program in Davis, 1st ed, p.332; 2d ed does not have code}
      label
         EarlyOut;
      var
         A    : tTrendMatrix;
         B,C  : tTrendVector;
         IOrd2,I,J,Pts,x,y       : integer;
         z : float32;
         {$IfDef OptionSaveSlopeComputePoints} xstring,ystring,zstring : shortstring; {$EndIf}

            procedure AddPointToTrendSurface(HowCompute : tSlopeCurveCompute; xutm,yutm,zmeters : float32; var A : tTrendMatrix; var B,C  : tTrendVector;
                IOrd2 : integer; var Pts : integer {$IfDef OptionSaveSlopeComputePoints} ; var xstring,ystring,zstring : shortstring {$EndIf});  inline;
            var
               j,k,jb,kb : integer;
            begin
                JB := 1;
                for J := 1 to HowCompute.LSQorder do begin
                   for k := 1 to J do begin
                      inc(JB);
                      KB := JB  - J;
                      C[JB] := C[KB] * xutm;
                   end {for k};
                   inc(JB);
                   C[JB] := C[KB] * yutm;
                end {for j};
                for j := 1 to IORD2 do begin
                   B[J] := B[J] + C[J] * zMeters;
                   for K := 1 to IORD2 do A[J,K] := A[J,K] + C[J] * C[K];
                end {for j};
                inc(Pts);
                {$IfDef OptionSaveSlopeComputePoints}
                   if SaveSlopeComputationPoints then begin
                      xstring := xstring + RealToString(xutm,-12,-2) + ',';
                      ystring := ystring + RealToString(yutm,-12,-2) + ',';
                      zstring := zstring + RealToString(zmeters,-12,-2) + ',';
                   end;
                {$EndIf}
            end;

      begin {ComputeTrendSurfaceForSlopeAspect}
         Result := false;
         C[1] := 1.0;
         for i := 1 to MaxMatrixSize do B[i] := 0;

         IORD2 := succ(HowCompute.LSQorder)*(HowCompute.LSQorder+2) div 2;
         {ZERO SLE MATRIX }
         for I := 1 to IORD2 do begin
            B[I] := 0;
            for J := 1 to IORD2 do A[I,J] := 0;
         end;

         {$IfDef OptionSaveSlopeComputePoints}
            if SaveSlopeComputationPoints then begin
               xstring := 'x = [';
               ystring := 'y = [';
               zstring := 'z = [';
            end;
         {$EndIf}

         Pts := 0;
         if (HowCompute.UsePoints = UseAll) then begin
            for x := -HowCompute.WindowRadius to HowCompute.WindowRadius do begin
               for y := -HowCompute.WindowRadius to HowCompute.WindowRadius do begin
                   if GetElevMetersOnGrid(Col+x,Row+y,z) then begin
                      AddPointToTrendSurface(HowCompute,x * SlopeAsp.dx,y*SlopeAsp.dy,z,A,B,C,Iord2,Pts {$IfDef OptionSaveSlopeComputePoints} ,xstring,ystring,zstring {$EndIf});
                   end
                   else begin
                      if HowCompute.RequireFullWindow then exit;
                   end;
                  {$IfDef SlopeWindowEdgeEffect}
                    if (TestEdgeEffect) and (HowCompute.LSQorder > 1) and (Pts >= TrendSurfacePointsRequired[HowCompute.LSQorder]) then begin
                       goto EarlyOut;
                    end;
                  {$EndIf}
               end;
            end;
         end
         else if (HowCompute.UsePoints = UseEdge) then begin
            for x := -HowCompute.WindowRadius to HowCompute.WindowRadius do begin
               for y := -HowCompute.WindowRadius to HowCompute.WindowRadius do begin
                  if ((x=-HowCompute.WindowRadius) or (x=HowCompute.WindowRadius)) or ((y=-HowCompute.WindowRadius) or (y=HowCompute.WindowRadius)) then begin
                     if GetElevMetersOnGrid(Col+x,Row+y,z) then begin
                        AddPointToTrendSurface(HowCompute,x * SlopeAsp.dx,y*SlopeAsp.dy,z,A,B,C,Iord2,Pts {$IfDef OptionSaveSlopeComputePoints} ,xstring,ystring,zstring {$EndIf});
                     end
                     else begin
                        if HowCompute.RequireFullWindow then exit;
                     end;
                  end;
               end;
            end;
         end
         else if (HowCompute.UsePoints = UseQueens) then begin
            if SurroundedPointElevs(Col,Row,SlopeAsp.znw,SlopeAsp.zw,SlopeAsp.zsw,SlopeAsp.zn,SlopeAsp.z,SlopeAsp.zs,SlopeAsp.zne,SlopeAsp.ze,SlopeAsp.zse,HowCompute.WindowRadius) then begin
               AddPointToTrendSurface(HowCompute,-HowCompute.WindowRadius * SlopeAsp.dx,HowCompute.WindowRadius*SlopeAsp.dy,SlopeAsp.znw,A,B,C,Iord2,Pts {$IfDef OptionSaveSlopeComputePoints} ,xstring,ystring,zstring {$EndIf});
               AddPointToTrendSurface(HowCompute,0,HowCompute.WindowRadius*SlopeAsp.dy,SlopeAsp.zn,A,B,C,Iord2,Pts {$IfDef OptionSaveSlopeComputePoints} ,xstring,ystring,zstring {$EndIf});
               AddPointToTrendSurface(HowCompute,HowCompute.WindowRadius * SlopeAsp.dx,HowCompute.WindowRadius*SlopeAsp.dy,SlopeAsp.zne,A,B,C,Iord2,Pts {$IfDef OptionSaveSlopeComputePoints} ,xstring,ystring,zstring {$EndIf});
               AddPointToTrendSurface(HowCompute,HowCompute.WindowRadius * SlopeAsp.dx,0,SlopeAsp.ze,A,B,C,Iord2,Pts {$IfDef OptionSaveSlopeComputePoints} ,xstring,ystring,zstring {$EndIf});
               AddPointToTrendSurface(HowCompute,HowCompute.WindowRadius * SlopeAsp.dx,-HowCompute.WindowRadius*SlopeAsp.dy,SlopeAsp.zse,A,B,C,Iord2,Pts {$IfDef OptionSaveSlopeComputePoints} ,xstring,ystring,zstring {$EndIf});
               AddPointToTrendSurface(HowCompute,0,-HowCompute.WindowRadius*SlopeAsp.dy,SlopeAsp.zs,A,B,C,Iord2,Pts {$IfDef OptionSaveSlopeComputePoints} ,xstring,ystring,zstring {$EndIf});
               AddPointToTrendSurface(HowCompute,-HowCompute.WindowRadius * SlopeAsp.dx,-HowCompute.WindowRadius*SlopeAsp.dy,SlopeAsp.zsw,A,B,C,Iord2,Pts {$IfDef OptionSaveSlopeComputePoints} ,xstring,ystring,zstring {$EndIf});
               AddPointToTrendSurface(HowCompute,-HowCompute.WindowRadius * SlopeAsp.dx,0,SlopeAsp.zw,A,B,C,Iord2,Pts {$IfDef OptionSaveSlopeComputePoints} ,xstring,ystring,zstring {$EndIf});
            end
            else exit;
         end;

         {$IfDef OptionSaveSlopeComputePoints}
            if SaveSlopeComputationPoints then begin
               csv := tStringList.Create;
               xstring[length(xstring)] := ']';
               ystring[length(ystring)] := ']';
               zstring[length(zstring)] := ']';
               csv.add(xstring);
               csv.add(ystring);
               csv.add(zstring);
               csv.SaveToFile('c:\temp\' + SlopeMethodName(HowCompute) + '_xyz.csv');
            end;
         {$EndIf}

         if (Pts < TrendSurfacePointsRequired[HowCompute.LSQorder]) then begin
            exit;
         end;
         EarlyOut:;
         begin
            SolveSLE(A,B,IORD2,1.0E-08);

            //this is true for all orders; 1 and 2 resturn the same results, 3 and 4 the same results, but differ from 1 and 2
            SlopeAsp.zx := B[2];
            SlopeAsp.zy := B[3];

            for I := 1 to MaxCoefs do SlopeAsp.B[i] := B[i];

            //if NeedSecondOrder then begin
               SlopeAsp.zxx := 2 * B[4];
               SlopeAsp.zyy := 2 * B[6];
               SlopeAsp.zxy := B[5];
               SlopeAsp.zxxx := 6 * b[7];
               SlopeAsp.zxxy := 2 * b[8];
               SlopeAsp.zxyy := 6 * b[9];
               SlopeAsp.zyyy := 2 * b[10];

               {$IfDef IlichEquations}
                  //per Ilich and others, 2023; used for curvatures with their equations, with a different order for the constants, and removing factor of 2 for their a and b
                  SlopeAsp.a := B[4]; // x^2
                  SlopeAsp.b := B[6]; // y^2
                  SlopeAsp.c := B[5]; // xy
                  SlopeAsp.d := B[2]; // x
                  SlopeAsp.e := B[3]; // y
                  SlopeAsp.f := B[1]; // constant
               {$EndIf}
            //end;

            {$IfDef RecordTrendSurfaceProblems} WriteLineToDebugFile('Trend Surface out'); {$EndIf}
            Result := true;
         end;
      end {ComputeTrendSurfaceForSlopeAspect};


begin
   Result := false;
   SlopeAsp.AspectDirTrue := 0;
   SlopeAsp.Slope := 0;
   if (HowCompute.AlgorithmName = smLSQ) then begin
      if SurroundedPointElevs(Col,Row,SlopeAsp.znw,SlopeAsp.zw,SlopeAsp.zsw,SlopeAsp.zn,SlopeAsp.z,SlopeAsp.zs,SlopeAsp.zne,SlopeAsp.ze,SlopeAsp.zse,1) then begin
         PixelSpacingAndRotation(Col,Row,Lat,Long,SlopeAsp.dx,SlopeAsp.dy,SlopeAsp.GridTrueAngle,MDDef.QuickSlopeSpacings);
         ComputeTrendSurfaceForSlopeAspect(SlopeAsp);
      end;
   end
   else begin
      if SurroundedPointElevs(Col,Row,SlopeAsp.znw,SlopeAsp.zw,SlopeAsp.zsw,SlopeAsp.zn,SlopeAsp.z,SlopeAsp.zs,SlopeAsp.zne,SlopeAsp.ze,SlopeAsp.zse,HowCompute.WindowRadius) then begin
         PixelSpacingAndRotation(Col,Row,Lat,Long,SlopeAsp.dx,SlopeAsp.dy,SlopeAsp.GridTrueAngle,MDDef.QuickSlopeSpacings);
         Result := true;
         SlopeAsp.dx := SlopeAsp.dx * HowCompute.WindowRadius;
         SlopeAsp.dy := SlopeAsp.dy * HowCompute.WindowRadius;
         with SlopeAsp do begin
            // first order partial derivatives
            if (HowCompute.AlgorithmName in [smShary,smEvansYoung]) then begin
               zx := (+zne+ze+zse-znw-zw-zsw) / (6 * dx);
               zy := (+znw+zn+zne-zsw-zs-zse) / (6 * dy);
            end
            else if (HowCompute.AlgorithmName = smZevenbergenThorne) then begin
               zx := (ze - zw) / (2 * dx);
               zy := (zn - zs) / (2 * dy);
            end
            else if (HowCompute.AlgorithmName = smHorn) then begin
               zx := ( zne + (2 * ze) + zse  - znw - (2 * zw) - zsw) / (8 * dx);
               zy := ( znw + (2 * zn) + zne  - zsw - (2 * zs) - zse) / (8 * dy);
            end;

            if NeedSecondOrder then begin // second order partial derivatives needed for curvature
               if (HowCompute.AlgorithmName in [smShary,smZevenbergenThorne,smEvansYoung,smHorn]) then begin
                  //CD2 method, getting the second order partials from just 3x3 window
                  if (MDDef.SlopeCompute.AlgorithmName = smZevenbergenThorne) then begin
                     zxx := (ze - 2 * z + zw) / (2 * sqr(dx));
                     zyy := (zn - 2 * z + zs) / (2 * sqr(dy));
                  end
                  else if (HowCompute.AlgorithmName = smEvansYoung) then begin
                     zxx := (znw + zw + zsw + zne + ze + zse - 2 * (z + zn + zs)) / (3 * sqr(dx));
                     zyy := (znw + zn + zne + zsw + zs + zse - 2 * (z + ze + zw)) / (3 * sqr(dx));
                  end
                  else if (HowCompute.AlgorithmName = smHorn) then begin
                     zxx := (znw + 2 * zw + zsw + zne + 2 * ze + zse - 2 * (z + 2 * zn + zs)) / (4 * sqr(dx));
                     zyy := (znw + 2 * zn + zne + zsw + 2 * zs + zse - 2 * (z + 2 * ze + zw)) / (4 * sqr(dx));
                  end
                  else if (HowCompute.AlgorithmName in [smShary]) then begin
                     zxx := ( znw + zne + zsw + zse - 2 * (zn + zs) + 3 * (zw + ze) - 6 * z) / (5 * sqr(dx));
                     zyy := ( znw + zne + zne + zse - 2 * (zw + ze) + 3 * (zn + zs) - 6 * z) / (5 * sqr(dy));
                  end;
                  zxy := (zne - znw + zsw - zse) / (4 * dx * dy);  //same for all algorithms
               end
               else begin
                  (*
                  //CD1 method, getting the second order partials from a 5x5 window, which will be in the Ring2 elevations
                  if SurroundedPointElevs(Col,Row,Ring2.znw,Ring2.zw,Ring2.zsw,Ring2.zn,Ring2.z,Ring2.zs,Ring2.zne,Ring2.ze,Ring2.zse,2) then begin
                     if (HowCompute.AlgorithmName = smZevenbergenThorne) then begin
                        zxx := (Ring2.ze - 2 * Ring2.z + Ring2.zw) / (4 * sqr(dx));
                        zyy := (Ring2.zn - 2 * Ring2.z + Ring2.zs) / (4 * sqr(dy));
                     end
                     else if (HowCompute.AlgorithmName = smEvansYoung) then begin
                        zxx := (Ring2.znw + Ring2.zw + Ring2.zsw + Ring2.zne + Ring2.ze + Ring2.zse - 2 * (Ring2.z + Ring2.zn + Ring2.zs)) / (6 * sqr(dx));
                        zyy := (Ring2.znw + Ring2.zn + Ring2.zne + Ring2.zsw + Ring2.zs + Ring2.zse - 2 * (Ring2.z + Ring2.ze + Ring2.zw)) / (6 * sqr(dx));
                     end
                     else if (HowCompute.AlgorithmName = smHorn) then begin
                        zxx := (Ring2.znw + 2 * Ring2.zw + Ring2.zsw + Ring2.zne + 2 * Ring2.ze + Ring2.zse - 2 * (Ring2.z + 2 * Ring2.zn + Ring2.zs)) / (8 * sqr(dx));
                        zyy := (Ring2.znw + 2 * Ring2.zn + Ring2.zne + Ring2.zsw + 2 * Ring2.zs + Ring2.zse - 2 * (Ring2.z + 2 * Ring2.ze + Ring2.zw)) / (8 * sqr(dx));
                     end;
                     zxy := (Ring2.zne - Ring2.znw + Ring2.zsw - Ring2.zse) / (4 * dy * dy);
                  end;
                  *)
               end;
            end;
         end;
      end;
   end;
   if Result then begin
      SlopeAsp.Slope := sqrt(sqr(SlopeAsp.zx) + sqr(SlopeAsp.zy));
      SlopeAsp.SlopePercent := 100 * SlopeAsp.Slope;
      SlopeAsp.SlopeDegree := ArcTan(SlopeAsp.Slope) / DegToRad;
      if NeedAspect then GetAspect(SlopeAsp);
   end;
end {proc GetSlopeAndAspect};


function tDEMDataSet.SlopePercent(HowCompute : tSlopeCurveCompute; XGrid,YGrid : integer; var Slope : float64; Degrees : boolean = false) : boolean;
var
   SlpAsp : tSlopeAspectRec;
begin
   Result := GetSlopeAndAspect(HowCompute,xgrid,ygrid,SlpAsp,false,false);
   if Result then begin
      if Degrees then Slope := SlpAsp.SlopeDegree
      else Slope := SlpAsp.SlopePercent
   end
   else Slope := -9999;
end;


function tDEMDataSet.GetSlopeAndAspectFromLatLong(HowCompute : tSlopeCurveCompute; Lat,Long : float64; var SlopeAspectRec : tSlopeAspectRec) : boolean;
var
   xg,yg  : integer;
begin
    LatLongDegreeToDEMGridInteger(Lat,Long,xg,yg);
    Result := GetSlopeAndAspect(HowCompute,xg,yg,SlopeAspectRec,true,false);
end;


function tDEMDataSet.SlopePercentFromLatLong(HowCompute : tSlopeCurveCompute; Lat,Long : float64) : float64;
var
   xgrid,ygrid : float64;
   SlopeAsp : tSlopeAspectRec;
begin
   LatLongDegreeToDEMGrid(Lat,Long,xgrid,ygrid);
   GetSlopeAndAspect(HowCompute,round(xgrid),round(ygrid),SlopeAsp,false);
   Result := SlopeAsp.SlopePercent;
end;


function tDEMDataSet.QuickReliefBox(Col,Row,BoxSize : integer; var Relief,Summit,BaseLevel,GeoRelief,Dropoff,Elev_Relf : float32) : boolean;
var
   Limits : tGridLimits;
begin
   SimpleBoxAroundPoint(Col,Row,BoxSize,Limits.XGridLow,Limits.YGridLow,Limits.XGridHigh,Limits.YGridHigh);
   Result := QuickRelief(Col,Row,Limits,Relief,Summit,BaseLevel,GeoRelief,Dropoff,Elev_relf);
end;


function tDEMDataSet.QuickRelief(Col,Row : integer; Limits : tGridLimits; var Relief,Summit,BaseLevel,GeoRelief,Dropoff,Elev_Relf : float32) : boolean;
var
   z,ave : float32;
begin
   Result := false;
   BoxAreaExtremeElevations(Limits,BaseLevel,Summit,ave);
   Relief := Summit - Baselevel;
   Elev_relf := (ave-BaseLevel) / (Summit - BaseLevel);
   if GetElevMeters(Col,Row,z) then begin
      // these are relative to elevation at the point passed in
      GeoRelief := Summit - z;
      Dropoff := z - BaseLevel;
      Result := true;
   end
   else begin
      GeoRelief := -999;
      Dropoff := -999;
   end;
end;


function tDEMDataSet.PointHasSpecifiedRelief(Col,Row,BoxSize,SampleFactor : integer; Relief : float64) : boolean;
var
   x1,x2,y1,y2,x,y : integer;
   z,zt : float32;
begin
   SimpleBoxAroundPoint(Col,Row,BoxSize,x1,y1,x2,y2);
   if GetElevMeters(Col,Row,zt) then begin
      x := x1;
      while x <= x2 do begin
        y := y1;
        while y <= y2 do begin
           if GetElevMeters(x,y,z) and (zt > z + Relief) then begin
             Result := true;
             exit;
            end;
            inc(y,SampleFactor);
        end;
        inc(x,SampleFactor);
      end;
   end;
   Result := false;
end;


function tDEMDataSet.GetRelief(Col,Row,BoxSize : integer; var AvgElev,Relief,ElevStdDev,PClower,TPI : float32) : boolean;
var
   z,MinZ,MaxZ,zc : float32;
   NumLower,NumInBox,x1,x2,y1,y2,x,y : integer;
   zs : ^bfarray32;
   MomentVar : tMomentVar;
begin
   MinZ := MaxSmallInt;
   MaxZ := -MaxSmallInt;
   SimpleBoxAroundPoint(Col,Row,BoxSize,x1,y1,x2,y2);
   MomentVar.NPts := 0;
   NumLower := 0;
   NumInBox := 0;
   if GetElevMeters(Col,Row,zc) then begin
      New(zs);
      for x := x1 to x2 do begin
         for y := y1 to y2 do begin
            inc(NumInBox);
            if GetElevMeters(x,y,z) then  begin
               if (z > MaxZ) then MaxZ := z;
               if (z < MinZ) then MinZ := z;
               if (z < zc) then inc(NumLower);
               zs^[MomentVar.NPts] := z;
               inc(MomentVar.NPts);
             end
             else inc(MomentVar.Missing);
         end;
      end;
      Relief := MaxZ - MinZ;
      if EnoughPoints(MomentVar) then begin
         Moment(zs^,MomentVar,msAfterStdDev);
         Result := true;
         PCLower := 100 * NumLower / MomentVar.NPts;
         TPI := (zc - AvgElev);
      end
      else Result := false;
      Dispose(zs);
      AvgElev := MomentVar.mean;
      ElevStdDev := MomentVar.std_dev;
   end
   else Result := false;
end;


procedure tDEMDataSet.BothOpennessMoments(GridLimits: tGridLimits; var UpOpenMoment,DownOpenMoment : tMomentVar);

      procedure GetBothOpennessInLongArray(GridLimits: tGridLimits; var NPts : int64;   var UpValues,DownValues : bfarray32; IncludeSeaLevel : boolean);
      var
         Col,Row,Incr : integer;
         UpOpen,DownOpen : float64;
         Graph : tThisBaseGraph;
      begin
         NPts := 0;
         Graph := Nil;
         Incr := GetSamplingSize(GridLimits);
         Col := GridLimits.XGridLow;
         while (Col <= GridLimits.XGridHigh) do begin
            Row := GridLimits.YGridLow;
            while (Row <= GridLimits.YGridHigh) do begin
               if (IncludeSeaLevel) or (not SeaLevelCell(Col,Row)) then begin
                  if FigureOpenness(Col,Row,MDDef.OpennessBoxRadiusPixels,MDDef.OpennessBoxRadiusPixels,MDDef.OpennessBoxRadiusPixels,UpOpen,DownOpen,Graph) then begin
                     UpValues[Npts] := UpOpen;
                     DownValues[Npts] := DownOpen;
                     inc(NPts);
                  end;
               end;
               inc(Row,Incr);
            end;
            inc(Col,Incr);
         end;
      end;

var
   ups, downs : ^bfarray32;
begin
   New(ups);
   New(downs);
   GetBothOpennessInLongArray(GridLImits,UpOpenMoment.NPts,ups^,downs^,false);
   DownOpenMoment := UpOpenMoment;
   moment(ups^,UpOpenMoment,msBeforeMedian);
   moment(downs^,DownOpenMoment,msBeforeMedian);
   Dispose(ups);
   Dispose(downs);
end;


function tDEMDataSet.SlopeMoments(GridLimits: tGridLimits; MomentStop : tMomentStop = msAll) : tMomentVar;
var
   zvs : ^bfarray32;
begin
   {$IfDef RecordMoments} WriteLineToDebugFile('tDEMDataSet.SlopeMoments in for ' + AreaName); {$EndIf}
   New(zvs);
   SlopeMomentsWithArray(GridLimits,Result,zvs^,MomentStop);
   Dispose(zvs);
   {$IfDef RecordMoments} WriteLineToDebugFile('tDEMDataSet.SlopeMoments out for ' + AreaName); {$EndIf}
end;


procedure tDEMDataSet.SlopeMomentsWithArray(GridLimits: tGridLimits; var SlopeMoment : tMomentVar; var zvs : bfarray32; MomentStop : tMomentStop = msAll);
begin
   {$IfDef RecordMoments} WriteLineToDebugFile('tDEMDataSet.SlopeMomentsWithArray in for ' + AreaName); {$EndIf}
   InitializeMomentVar(SlopeMoment);
   GetSlopesInLongArray(GridLimits,SlopeMoment.NPts,zvs,false);
   Moment(zvs,SlopeMoment,MomentStop);
   {$IfDef RecordMoments} WriteLineToDebugFile('tDEMDataSet.SlopeMomentsWithArray out for ' + AreaName); {$EndIf}
end;


procedure tDEMDataSet.GetSlopesInLongArray(GridLimits: tGridLimits; var NPts : int64; var Values : bfarray32; IncludeSeaLevel : boolean = true);
var
   Col,Row,Incr : integer;
   SlopeAspectRec : tSlopeAspectRec;
begin
   {$IfDef RecordMoments} WriteLineToDebugFile('tDEMDataSet.GetSlopesInLongArray in for ' + AreaName + ' ' + SlopeMethodName(MDDef.SlopeCompute,true)); {$EndIf}
   NPts := 0;
   Incr := GetSamplingSize(GridLimits);
   Incr := Incr * MDDef.StatSampleIncr;
   {$IfDef RecordMoments} WriteLineToDebugFile('tDEMDataSet.GetSlopesInLongArray incr=' + IntToStr(Incr)); {$EndIf}
   Col := GridLimits.XGridLow;
   while (Col <= GridLimits.XGridHigh) do begin
      Row := GridLimits.YGridLow;
      while (Row <= GridLimits.YGridHigh) do begin
         if (IncludeSeaLevel) or (not SeaLevelCell(Col,Row)) then begin
            if QuickEvansSlopeAndAspect(Col,Row,SlopeAspectRec) then begin
               Values[Npts] := SlopeAspectRec.SlopePercent;
               inc(NPts);
            end;
         end;
         inc(Row,Incr);
      end;
      inc(Col,Incr);
   end;
   {$IfDef RecordMoments} WriteLineToDebugFile('tDEMDataSet.GetSlopesInLongArray incr=' + IntToStr(Incr)); {$EndIf}
end;


procedure tDEMDataSet.RoughnessMomentsWithArray(GridLimits: tGridLimits; var MomentVar : tMomentVar; var zvs : bfarray32; MomentStop : tMomentStop = msAll);
begin
   InitializeMomentVar(MomentVar);
   GetRoughnessInLongArray(GridLimits,MomentVar.Npts,zvs);
   moment(zvs,MomentVar,MomentStop);
end;


procedure tDEMDataSet.GetRoughnessInLongArray(GridLimits: tGridLimits; var NPts : int64; var Values : bfarray32);
var
   Col,Row,Incr : integer;
   Ruff1 : float32;
begin
   NPts := 0;
   Incr := GetSamplingSize(GridLimits);
   Incr := Incr * MDDef.StatSampleIncr;
   Col := GridLimits.XGridLow;
   while (Col <= GridLimits.XGridHigh) do begin
      Row := GridLimits.YGridLow;
      while (Row <= GridLimits.YGridHigh) do begin
          if RoughnessFromSlopeSTD(Col,Row,MDDef.RoughnessBox,Ruff1) then begin
            Values[Npts] := Ruff1;
            inc(NPts);
         end;
         inc(Row,Incr);
      end;
      inc(Col,Incr);
   end;
end;


function tDEMDataSet.ElevationMoments(GridLimits: tGridLimits; MomentStop : tMomentStop = msAll) : tMomentVar;
var
   zvs : ^bfarray32;
begin
   New(zvs);
   ElevationMomentsWithArray(GridLimits,Result,zvs^,MomentStop);
   {$IfDef RecordMoments} WriteLineToDebugFile(AreaName + ' elev moments:  ' + ShortMomentResultsToString(Result)); {$EndIf}
   Dispose(zvs);
end;


procedure tDEMDataSet.ElevationMomentsWithArray(GridLimits: tGridLimits; var MomentVar : tMomentVar; var zvs : bfarray32; MomentStop : tMomentStop = msAll);
var
   Min,Max : float32;
begin
   InitializeMomentVar(MomentVar);
   GetElevationsInLongArray(GridLimits,MomentVar.NPts,zvs,Min,Max);
   moment(zvs,MomentVar,MomentStop);
end;

procedure tDEMDataSet.GetElevationsInLongArray(GridLimits: tGridLimits; var NPts : int64; var Values : bfarray32; var Min,Max : float32);
var
   Col,Row,Incr : integer;
   z : float32;
begin
   {$IfDef RecordMoments} WriteLineToDebugFile('tDEMDataSet.GetElevationsInLongArray in, ' + GridLimitsToString(GridLimits)); {$EndIf}
   Incr := GetSamplingSize(GridLimits);
   Incr := Incr * MDDef.StatSampleIncr;
   {$IfDef RecordMoments} WriteLineToDebugFile('tDEMDataSet.GetElevationsInLongArray, incr=' + IntToStr(incr)); {$EndIf}
   NPts := 0;
   Min := 99e38;
   Max := -99e38;
   Col := GridLimits.XGridLow;
   while (Col <= GridLimits.XGridHigh) do begin
      Row := GridLimits.YGridLow;
      while (Row <= GridLimits.YGridHigh) do begin
         if GetElevMeters(Col,Row,z) then begin
            Values[NPts] := z;
            Petmath.CompareValueToExtremes(z,min,max);
            inc(NPts);
         end;
         inc(Row,Incr);
      end;
      inc(Col,Incr);
   end;
   if (NPts > 0) then begin
      {$IfDef RecordMoments} WriteLineToDebugFile('GetElevationsInLongArray pre_sort, n=' + IntToStr(NPts) +  ' min=' + RealToString(min,-12,-4) + ' max=' + RealToString(max,-12,-4) ); {$EndIf}
      Petmath.HeapSort(NPts,Values);
      Max := Values[pred(NPts)];
      Min := Values[0];
   end;
   {$IfDef RecordMoments} WriteLineToDebugFile('GetElevationsInLongArray out, n=' + IntToStr(NPts) +  ' min=' + RealToString(min,-12,-4) + ' max=' + RealToString(max,-12,-4) ); {$EndIf}
end;



procedure tDEMDataSet.ElevationStatistics(GridLimits: tGridLimits; var Mean,Std : float32; var NPts : int64);
var
   MomentVar : tMomentVar;
begin
   MomentVar := ElevationMoments(GridLimits,msAfterStdDev);
   Mean := MomentVar.mean;
   Std := MomentVar.std_dev;
   Npts := MomentVar.NPts;
end;


procedure tDEMDataSet.GetSlopeMeanStd(GridLimits: tGridLimits; var Mean,Std : float32);
var
   zvs : ^bfarray32;
   MomentVar : tMomentVar;
begin
   New(zvs);
   SlopeMomentsWithArray(GridLimits,MomentVar,zvs^,msAfterStdDev);
   Dispose(zvs);
   Mean := MomentVar.mean;
   Std := MomentVar.std_dev;
end;

procedure tDEMDataSet.GetRoughnessMeanStd(GridLimits: tGridLimits; var Mean,Std : float32);
var
   zvs : ^bfarray32;
   MomentVar : tMomentVar;
begin
   New(zvs);
   RoughnessMomentsWithArray(GridLimits,MomentVar, zvs^,msAfterStdDev);
   Dispose(zvs);
   Mean := MomentVar.mean;
   Std := MomentVar.std_dev;
end;


{$EndIf}


function tDEMDataSet.ContourLineCrossing(x, y: integer; z : float64): boolean;
const
   b = 0.001;
var
  zs : array[0..8] of float32;
  i : integer;
begin
   Result := false;
   GetNineElevMeters(x,y,zs[1],zs[2],zs[3],zs[4],zs[0],zs[5],zs[6],zs[7],zs[8]);
   for i := 0 to 8 do zs[i] := zs[i] - z;
   if abs(zs[0]) < b then begin
      for i := 1 to 8 do begin
          if abs(zs[i] - zs[0]) > b then begin
             Result := true;
             exit;
          end;
      end;
   end
   else if zs[0] > 0 then begin
      for i := 1 to 8 do begin
          if zs[i] < 0 then begin
             Result := true;
             exit;
          end;
      end;
   end
   else if zs[0] < 0 then begin
      for i := 1 to 8 do begin
          if zs[i] > 0 then begin
             Result := true;
             exit;
          end;
      end;
   end;
end;


function tDEMDataSet.FigureEntropy : float64;
type
   tCountArray = array[0..5000] of LongInt;
   tCountReals = array[0..5000] of float64;
var
   CountArray : ^tCountArray;
   CountReals : ^tCountReals;
   NumValues,
   i,j,z : integer;
begin
   if (DEMheader.MaxElev - DEMheader.MinElev > 5000) or (DEMheader.DEMPrecision = FloatingPointDEM) then begin
      Result := -1;
      exit;
   end;
   New(CountArray);
   New(CountReals);
   for i := 0 to 5000 do begin
      CountArray^[i] := 0;
      CountReals^[i] := 0;
   end;

   NumValues := 0;
   for i := 1 to (DEMheader.NumCol-2) do begin
      for j := 1 to (DEMheader.NumRow-2) do begin
         z := SmallIntElevations[i]^[j];
         if (z <> MaxSmallInt) then begin
            inc(CountArray^[z-round(DEMheader.MinElev)]);
            inc(NumValues);
         end {if};
      end {for j};
   end {for i};

   Result := 0;
   for z := round(DEMheader.MaxElev) downto round(DEMheader.MinElev) do begin
      i := z - round(DEMheader.MinElev);
      if CountArray^[i] > 0 then Result := Result - CountArray^[i]/NumValues * ln(CountArray^[i]/NumValues);
   end;
   Dispose(CountArray);
   Dispose(CountReals);
end;



procedure tDEMDataSet.DisposeNormals;
var
   i : integer;
begin
   for i := 1 to 3 do CloseSingleDEM(Normals[i]);
end;


function tDEMDataSet.NormalAtPoint(Col,Row : integer; var n1,n2,n3 : float32) : boolean;
var
  SlopAsp : tSlopeAspectRec;
begin
   Result := GetSlopeAndAspect(MDDef.SlopeCompute,Col,Row,SlopAsp);
   if Result then begin
      //if (SlopAsp.SlopeDegree < 0.0001) then SlopAsp.AspectDirTrue := 0;
      n1 := sinDeg(SlopAsp.SlopeDegree) * sinDeg(SlopAsp.AspectDirTrue);
      n2 := sinDeg(SlopAsp.SlopeDegree) * cosDeg(SlopAsp.AspectDirTrue);
      n3 := cosDeg(SlopAsp.SlopeDegree);
   end;
end;

function tDEMDataSet.DownhillVectorAtPoint(Col,Row : integer; var n1,n2,n3 : float32) : boolean;
var
  SlopAsp : tSlopeAspectRec;
begin
   Result := GetSlopeAndAspect(MDDef.SlopeCompute,Col,Row,SlopAsp);
   if Result then begin
      //if (SlopAsp.SlopeDegree < 0.0001) then SlopAsp.AspectDirTrue := 0;
      SlopAsp.SlopeDegree := 90 - SlopAsp.SlopeDegree;
      n1 := sinDeg(SlopAsp.SlopeDegree) * sinDeg(SlopAsp.AspectDirTrue);
      n2 := sinDeg(SlopAsp.SlopeDegree) * cosDeg(SlopAsp.AspectDirTrue);
      n3 := cosDeg(SlopAsp.SlopeDegree);
   end;
end;


function tDEMDataSet.FindReliefInflectionGraph(xg,yg : integer; var Distance,Relief : float64) : boolean;
var
   i,Plat : integer;
   Summit,BaseLevel,GeoRelief,ThisRelief,ThisDistance,Dropoff,AvgElev : float32;
begin
    i := Round(MDDef.FirstBoxSize / AverageSpace);
    Result := false;
    Relief := -12;
    repeat
       ThisDistance := i * AverageSpace;
       QuickReliefBox(xg,yg,round(ThisDistance),ThisRelief,Summit,BaseLevel,GeoRelief,Dropoff,AvgElev);
       if (ThisRelief > Relief) then begin
          Plat := 0;
          Relief := ThisRelief;
          Distance := ThisDistance;
       end
       else begin
          inc(Plat);
          if (Plat > MDDef.PlateauTolerance) then begin
             Result := true;
          end;
       end;
       inc(i);
    until Result or (i > DEMheader.NumCol) or (i > DEMheader.NumRow) or (ThisDistance > MDdef.LastBoxSize);
end;


procedure tDEMDataSet.FractalBox(GridLimits: tGridLimits; var FracDim,r : float64; SkipDraw : boolean = false; CloseGraph : boolean = false);
var
   Results : tStringList;
   DoResults : boolean;

   function DoBox(Col,Row,Step : integer; var area : float64) : boolean;
   var
      a,b,c,d : float32;
      e, w,x,y,z, o,p,q,r, sa,sb,sc,sd, aa,ab,ac,ad,
      XSpace,YSpace,DiaSpace : float64;
   begin
      Result := false;
      //     d        c
      //     a        b
      try
         if GetElevMeters(Col,Row,a) and GetElevMeters(Col+Step,Row,b) and
            GetElevMeters(Col+Step,Row+Step,c) and GetElevMeters(Col,Row+Step,d) then begin
                e := 0.25 * (a + b + c + d);
                XSpace := Step;
                YSpace := Step;
                DiaSpace := 0.5 * sqrt_2 * Step;

                w := sqrt( sqr(a-b) + sqr(XSpace));
                x := sqrt( sqr(b-c) + sqr(YSpace));
                y := sqrt( sqr(c-d) + sqr(XSpace));
                z := sqrt( sqr(a-d) + sqr(YSpace));

                o := sqrt( sqr(a-e) + sqr(DiaSpace));
                p := sqrt( sqr(b-e) + sqr(DiaSpace));
                q := sqrt( sqr(c-e) + sqr(DiaSpace));
                r := sqrt( sqr(d-e) + sqr(DiaSpace));

                sa := 0.5 * (w + p + o);
                sb := 0.5 * (x + p + q);
                sc := 0.5 * (y + q + r);
                sd := 0.5 * (z + o + r);

                aa := sqrt( abs( sa * (sa - w) * (sa - p) * (sa - o)));
                ab := sqrt( abs( sb * (sb - x) * (sb - p) * (sb - q)));
                ac := sqrt( abs( sc * (sc - y) * (sc - q) * (sc - r)));
                ad := sqrt( abs( sd * (sd - z) * (sd - o) * (sd - r)));

                area := aa + ab + ac + ad;
                Result := true;
         end;
      except
         on Exception do begin
            Result := false;
            {$IfDef TriPrismErrors} MessageToContinue('TriPrism DoBox error'); {$EndIf}
         end;
      end;
   end;

   function DoStepArea(Step : integer) : float64;
   var
      Col,Row,Total,Missing : integer;
      MissingMult,EdgeMult,
      AreaInc    : float64;
   begin
      try
         Result := 0;
         Missing := 0;
         Total := 0;
         Col := GridLimits.XGridLow;
         while (Col < pred(GridLimits.XGridHigh-Step)) do begin
            Row := GridLimits.YGridLow;
            while (Row < pred(GridLimits.YGridHigh-Step))  do begin
               if DoBox(Col,Row,Step,AreaInc) then Result := Result + AreaInc
               else inc(Missing);
               inc(Total);
               inc(Row,Step);
            end;
            inc(Col,Step);
         end;
         if (Result > 0.00001) and (Total > Missing) then begin
            if (Missing > 0) then begin
               MissingMult := Total / (Total - Missing);
            end
            else MissingMult := 1;
            EdgeMult := (GridLimits.XGridHigh-GridLimits.XGridLow) * (GridLimits.YGridHigh-GridLimits.YGridLow) /  (Total * Step * Step);
            if DoResults then Results.Add(IntegerToString(Total,8) + IntegerToString(Missing,8) + RealToString(Step * AverageSpace,8,1) + RealToString(MissingMult,10,2)
                 + RealToString(EdgeMult,8,2) + RealToString(Result,18,2) + RealToString(Result * MissingMult * EdgeMult,18,2));
            Result := Result * MissingMult * EdgeMult;
         end;
      except
         on Exception do begin
            Result := 0.0;
            {$IfDef TriPrismErrors} MessageToContinue('TriPrism DoStepArea error'); {$EndIf}
         end;
      end;
   end;

var
   Step,n,Valid : integer;
   a,b,Area : float64;
   Graph :  TThisBaseGraph;
   v         : array[1..2] of float32;
   TStr      : ShortString;
   rFile : file;
begin
   {$IfDef TriPrismResults}
      DoResults := true;
      WriteLineToDebugFile('');
   {$Else}
      DoResults := (not SkipDraw);
   {$EndIf}
   ShowHourglassCursor;
    try
      try
         Graph := TThisBaseGraph.Create(Application);
         //Graph.GraphDraw.SkipDrawing := SkipDraw;
         if DoResults then begin
            Results := tStringList.Create;
            Results.Add('Triangular prism fractal dimension, ' + AreaName);
            Results.Add('');
            Results.Add('  Boxes   Holes   Size (m)   Hole    Edge     Raw area         Corrected Area');
            Results.Add('==============================================================================');
         end;

         with Graph,GraphDraw do begin
            VertLabel := 'log(surface area)';
            HorizLabel := 'log(resolution area)';
            OpenDataFile(rfile,'');
            Valid := 0;
            Step := 1;
            repeat
               Area := DoStepArea(Step);
               if (Area > 0.0001) then begin
                  v[1] := ln(sqr(Step));
                  v[2] := ln(area);
                  BlockWrite(rfile,v,1);
                  inc(Valid);
               end;
               Step := Step * 2;
            until (Step > DEMheader.NumCol) or (Step > DEMheader.NumRow);
            CloseFile(RFile);
         end;

         Graph.AutoScaleAndRedrawDiagram;
         if (Valid >= 4) then begin
            Graph.FitGraph({true,}fitLinear,2,Graph.GraphDraw.DataFilesPlotted.Strings[0], a,b,r,n);
            FracDim := (2 - b);
            TStr := RealToString(FracDim,-6,2) + ' ';
            if DoResults then begin
               Results.Add('');
               Results.Add('Fractal dimension: ' + TStr);
            end;
         end
         else begin
            FracDim := -999;
            TStr := '';
            {$IfDef TriPrismErrors} MessageToContinue('Not enough valid (' + IntToStr(Valid) + ')'); {$EndIf}
         end;

         if DoResults then begin
            if not SkipDraw then begin
               Graph.Caption := 'Triangular prism fractal, ' + TStr + AreaName;
               Petmar.DisplayAndPurgeStringList(Results,'Triangular Prism Fractal, ' + AreaName);
            end;
            {$IfDef TriPrismResults}
               WriteStringListToDebugFile(Results);
               Results.Free;
            {$EndIf}
         end;
      except
          on Exception do begin
            FracDim := -999;
            {$IfDef TriPrismErrors} MessageToContinue('TriPrism overall exception'); {$EndIf}
          end;
      end;
   finally
      if CloseGraph and (Graph <> Nil) then begin
         Graph.Close;
         Graph.Free;
      end;
   end;
   ShowDefaultCursor;
end;


procedure tDEMDataSet.EntireDEMFractalBox;
var
   FracDim,r  : float64;
begin
   FractalBox(FullDEMGridLimits,FracDim,r);
end;


procedure tDEMDataSet.VariogramGamma(GridLimits: tGridLimits; var EastWest,NorthSouth,NESW,NWSE : float32);
var
   Num,Col,Row : integer;
   Elev  : tElevFloatArray;
begin
   ClipDEMGridInteger(GridLimits.XGridLow,GridLimits.YGridLow);
   ClipDEMGridInteger(GridLimits.XGridHigh,GridLimits.YGridHigh);
   Num := 0;
   EastWest := 0;
   NorthSouth := 0;
   NESW := 0;
   NWSE := 0;
   for Col := GridLimits.XGridLow to pred(GridLimits.XGridHigh) do begin
      for Row := GridLimits.YGridLow to pred(GridLimits.YGridHigh) do begin
          if GetElevSquareMeters(Col + 0.5, Row - 0.5,Elev) then begin
             inc(Num);
             EastWest := EastWest + sqr(Elev[4]-Elev[3]);
             NorthSouth := NorthSouth + sqr(Elev[4]-Elev[1]);
             NESW := NESW + sqr(Elev[3]-Elev[1]);
             NWSE := NWSE + sqr(Elev[4]-Elev[2]);
          end;
      end;
   end;
   EastWest := EastWest / Num / sqr(AverageXSpace);
   NorthSouth := NorthSouth / Num / sqr(AverageYSpace);
   NESW := NESW / Num / sqr(AverageDiaSpace);
   NWSE := NWSE / Num / sqr(AverageDiaSpace);
end;


procedure tDEMDataSet.ComputeVariogram(GridLimits: tGridLimits);  //SkipDrawing : boolean);
const
   MaxDist = 5000;
   DirStr : array[1..4] of shortstring = ('N-S','E-W','NE-SW','NW-SE');
type
   SVarrayType = array[0..MaxDist] of float32;
var
   ThisGraph : tThisBaseGraph;
   SVArray,DistX : array[1..4] of SVArrayType;
   Dist,MaxHoriz,{n,}Col,Row,i,j : integer;
   NumPts : array[1..4,0..MaxDist] of LongInt;
   v1,v2,v3,MaxSemiVar,dFactor, {a,b,r,}EastWest,NorthSouth,NESW,NWSE,
   //SlopeEastWest,SlopeNorthSouth,SlopeNESW,SlopeNWSE : float32;
   z,zp   : float32;
   Rfile  : file;
   v      : array[1..2] of float32;
   TStr   : ShortString;
   Results : tStringList;


    procedure CheckNeighbor(DoCol,DoRow,i,DirInt : integer);
    begin
       if GetElevMeters(DoCol,DoRow,z) then begin
          SVArray[DirInt][i] := SVArray[DirInt][i] + sqr(zp - z);
          inc(NumPts[DirInt,i]);
       end;
    end {proc};


    procedure DistanceArray;
    var
       i : integer;
    begin
      if MDDef.VariogramOptionsRecord.OldMethod then begin
         for i := 1 to Dist do begin
            DistX[1][i] := dFactor * i * AverageYSpace;
            DistX[2][i] := dFactor * i * AverageXSpace;
            DistX[3][i] := dFactor * i * AverageDiaSpace;
            DistX[4][i] := dFactor * i * AverageDiaSpace;
         end;
      end;
    end;


begin
   {$IfDef RecordVariogram} WriteLineToDebugFile('tDEMDataSet.ComputeVariogram in for ' + AreaName);{$EndIf}
   with MDDef.VariogramOptionsRecord do if DoGraph {or DoSlopes} then begin
      Dist := round(DistanceOut / AverageXSpace);

      for j := 1 to 4 do begin
         for i := 0 to Dist do begin
            SVArray[j][i] := 0;
            NumPts[j,i] := 0;
         end {for i};
      end {for j};

      OldMethod := true;

      Col := GridLimits.XGridLow;
      if ShowSatProgress then StartProgress('Variogram ' + AreaName);
      while Col <= GridLimits.XGridHigh do begin
         if ShowSatProgress then UpdateProgressBar((Col-GridLimits.XGridLow)/(GridLimits.XGridHigh-GridLimits.XGridLow));
         Row := GridLimits.YGridLow;
         while Row <= GridLImits.YGridHigh do begin
            if GetElevMeters(Col,Row,zp) then begin
               if OldMethod then begin
                  i := 1;
                  while (i <= Dist) do begin
                     CheckNeighbor(Col,Row+i,i,1);
                     CheckNeighbor(Col,Row-i,i,1);
                     CheckNeighbor(Col+i,Row,i,2);
                     CheckNeighbor(Col-i,Row,i,2);
                     CheckNeighbor(Col+i,Row+i,i,3);
                     CheckNeighbor(Col-i,Row-i,i,3);
                     CheckNeighbor(Col-i,Row+i,i,4);
                     CheckNeighbor(Col+i,Row-i,i,4);
                     inc(i,GraphSkip);
                  end {for i};
               end;
            end {if};
            inc(Row,Skip);
         end {while};
         inc(Col,Skip);
      end {while};
      EndProgress;

      dFactor := 1;
      DistanceArray;

     {$IfDef RecordVariogram} WriteLineToDebugFile('tDEMDataSet.ComputeVariogram normalize'); {$EndIf}
      MaxSemiVar := 0;
      MaxHoriz := 0;
      for j := 1 to 4 do begin
         i := 1;
         while (i <= Dist) do begin
            if (NumPts[j,i] < PointsRequired) then SVArray[j][i] := MaxInt
            else begin
               {$IfDef RecordVariogramFull} WriteLineToDebugFile(IntegerToString(i,6) + IntegerToString(j,6) + RealToString(SVArray[j][i],18,2) + IntegerToString(NumPts[j,i],8)); {$EndIf}
               v1 := SVArray[j][i];
               v2 := NumPts[j,i];
               v3 := DistX[j][i];
               SVArray[j][i] := 0.5 * SVArray[j][i] / NumPts[j,i] / DistX[j][i];
               if SemiVar then SVArray[j][i] := sqrt(SVArray[j][i]);
               if (SVArray[j][i] > MaxSemiVar) then MaxSemiVar := SVArray[j][i];
               if (i > MaxHoriz) then MaxHoriz := 1;
            end;
            inc(i,GraphSkip);
         end {while};
      end {for j};
      {$IfDef RecordVariogram} WriteLineToDebugFile('tDEMDataSet.ComputeVariogram graph'); {$EndIf}
      ThisGraph := TThisBaseGraph.Create(Application);
      //ThisGraph.GraphDraw.SkipDrawing := SkipDrawing;
      TStr := AreaName;
      ThisGraph.GraphDraw.VertLabel := 'Variance (m)';
      if SemiVar then ThisGraph.GraphDraw.VertLabel := 'Semi ' + ThisGraph.GraphDraw.VertLabel;
      if LogLog then begin
         ThisGraph.GraphDraw.HorizLabel := 'Log Distance (m)';
         DFactor := 1;
         ThisGraph.GraphDraw.VertLabel := 'Log ' + ThisGraph.GraphDraw.VertLabel;
      end
      else begin
         DFactor := 0.001;
         ThisGraph.GraphDraw.HorizLabel := 'Distance (km)';
      end;
      DistanceArray;

      {if (not BaseGraf.CreateGraphHidden) then} ThisGraph.Caption := TStr + ' Semivariograms 4 directions';
      (*
      ThisGraph.GraphDraw.LegendList := tStringList.Create;
      ThisGraph.GraphDraw.LegendList.Add('N-S');
      ThisGraph.GraphDraw.LegendList.Add('E-W');
      ThisGraph.GraphDraw.LegendList.Add('NE-SW');
      ThisGraph.GraphDraw.LegendList.Add('NW-SE');
      *)
      {$IfDef RecordVariogram} WriteLineToDebugFile('tDEMDataSet.ComputeVariogram create files'); {$EndIf}
      for i := 1 to 4 do begin
         ThisGraph.GraphDraw.FileColors256[1] := ConvertTColorToPlatformColor(WinGraphColors(i));
         ThisGraph.OpenDataFile(Rfile,DirStr[i]);
         j := 1;
         while (j <= Dist) do begin
            v[2] := SVArray[i][j];
            if v[2] < pred(MaxInt) then begin
               v[1] := DistX[i][j];
               if v[1] < dFactor * DistanceOut then begin
                  if LogLog then begin
                     v[1] := log10(v[1]);
                     v[2] := log10(v[2]);
                  end;
                  BlockWrite(rfile,v,1);
               end;
            end;
            inc(j,GraphSkip);
         end;
         CloseFile(Rfile);
      end;
      {$IfDef RecordVariogram} WriteLineToDebugFile('tDEMDataSet.ComputeVariogram autodraw'); {$EndIf}
      ThisGraph.AutoScaleAndRedrawDiagram;
   end;

   Results := Nil;
   if MDDef.VariogramOptionsRecord.DoSlopes or MDDef.VariogramOptionsRecord.DoGamma then begin
      Results := tStringList.Create;
   end;

   if MDDef.VariogramOptionsRecord.DoGamma then begin
      VariogramGamma(GridLimits,EastWest,NorthSouth,NESW,NWSE);
      Results.Add('Variogram Gammas, ' + AreaName);
      Results.Add('N-S:'+ RealToString(NorthSouth,10,4));
      Results.Add('NE-SW:'+ RealToString(NESW,8,4));
      Results.Add('E-W:'+ RealToString(EastWest,10,4));
      Results.Add('SE-NW:'+ RealToString(NWSE,8,4));
   end;
   if (Results <> Nil) then begin
      if MDDef.VariogramOptionsRecord.ShowTextOutput then Petmar.DisplayAndPurgeStringList(Results,'Variogram ' + AreaName)
      else Results.Free;
   end;
end;



procedure tDEMDataSet.BoxStatsDB(BoxSize : integer = 0);
const
   MaxSize = 50000;
var
   Results : tStringList;
   Col,Row,x,y : integer;
   z1: float32;
   Lat,Long : float64;
   MomentVar : tMomentVar;
   fName : PathStr;
   xs : array[0..MaxSize] of float32;
begin
   if (BoxSize = 0) then ReadDefault('Box size (grid cells)',BoxSize);

   Results := tStringList.Create;
   Results.Add('LAT,LONG,MEAN,STD_DEV,MEDIAN,N');

   Col := 0;
   StartProgress('DB create');
   while Col <= DEMheader.NumCol do begin
      UpdateProgressBar(Col/DEMheader.NumCol);
      Row := 0;
      while Row <= DEMheader.NumRow do begin
         MomentVar.NPts := 0;
         for x := Col to Col + pred(BoxSize) do begin
            for y := Row to Row + pred(BoxSize) do begin
               if GetElevMeters(x,y,z1) then begin
                  xs[MomentVar.NPts] := z1;
                  inc(MomentVar.NPts);
               end;
            end;
         end;
         if (MomentVar.NPts > 0) then begin
            Moment(xs,MomentVar,msAll);
            DEMGridToLatLongDegree(Col + succ(Boxsize div 2), Row + succ(Boxsize div 2),Lat,Long);
            Results.Add(RealToString(Lat,-12,-7) + ',' + RealToString(Long,-12,-7) + ',' + RealToString(MomentVar.mean,-12,-2) + ',' + RealToString(MomentVar.std_dev,-12,-2) + ',' + RealToString(MomentVar.Median,-12,-2) + ',' + IntToStr(MomentVar.NPts));
         end;
         inc(Row,BoxSize);
      end;
      inc(Col,BoxSize);
   end;
   EndProgress;
   fName := System.IOUtils.TPath.Combine(MDTempDir, AreaName + '_stats.csv');

   {$IfDef NoMapOptions}
   {$Else}
      SelectionMap.StringListToDBonMap(Results,fName);
   {$EndIf}
end;


{$IfDef AllowGeomorphometry}
   procedure tDEMDataSet.GetBoxGridSizeDiameter(BoxSizeMeters : integer; var XBoxGridSize,YBoxGridSize : integer; var BoxSizeString : shortstring);
   begin
       XBoxGridSize := round(BoxSizeMeters / AverageXSpace);
       YBoxGridSize := round(BoxSizeMeters / AverageYSpace);
       BoxSizeString := '_' +  IntToStr(BoxSizeMeters) + '_m' ;
   end;
{$EndIf}


function tDEMDataSet.InTerrainCategory(x,Y : integer; TerrainCategory : tTerrainCatDefinition) : boolean;
var
   Relief,Summit,BaseLevel,GeoRelief,Dropoff,AvgElev,z : float32;
   SlopeAspectRec : tSlopeAspectRec;
begin
   Result := false;
   if GetElevMeters(x,y,z) then with TerrainCategory do begin
      if (not ElevationDEM) then Result := (z >= CatMinElev) and (z <= CatMaxElev)
      else begin
         Result := true;
         if UseElevation then Result := (z >= CatMinElev) and (z <= CatMaxElev);
         if UseSlope or UseAspect then begin
            if not GetSlopeAndAspect(MDDef.SlopeCompute,x,y,SlopeAspectRec) then begin
               Result := false;
               exit;
            end;
         end;
         if UseSlope then Result := Result and (SlopeAspectRec.SlopePercent >= CatMinSlope) and (SlopeAspectRec.SlopePercent <= CatMaxSlope);
         if UseRelief then begin
            QuickReliefBox(x,y,CatReliefRadius,Relief,Summit,BaseLevel,GeoRelief,Dropoff,AvgElev);
            Result := Result and (Relief >= CatMinRelief) and (Relief <= CatMaxRelief);
         end;
         if UseAspect then Result := Result and ((SlopeAspectRec.Dir in CatAspects) or (SlopeAspectRec.SlopePercent < 0.0001));
      end;
   end;
end;


function tDEMDataSet.IsSpire(Col,Row,dx,dy : integer; var SpireHeightM : float32; var NumLower : integer) : boolean;
var
   z,zp : float32;
   Npts : integer;

      function ElevMeters(x,y : integer) : float32;
      begin
         if GetElevMeters(x,y,z) then begin
             SpireheightM := SpireHeightM + z;
             Inc(Npts);
         end;
      end;

begin
    Result := false;
    if GetElevMeters(Col,Row,z) then begin
       NumLower := 0;
       if GetElevMeters(Col+dx,Row,zp) and (z > zp + MDDef.SpireHeight) then inc(NumLower);
       if GetElevMeters(Col-dx,Row,zp) and (z > zp + MDDef.SpireHeight) then inc(NumLower);
       if GetElevMeters(Col,Row+dy,zp) and (z > zp + MDDef.SpireHeight) then inc(NumLower);
       if GetElevMeters(Col,Row-dy,zp) and (z > zp + MDDef.SpireHeight) then inc(NumLower);
       if GetElevMeters(Col+dx,Row+dy,zp) and (z > zp + MDDef.SpireHeight) then inc(NumLower);
       if GetElevMeters(Col-dx,Row+dy,zp) and (z > zp + MDDef.SpireHeight) then inc(NumLower);
       if GetElevMeters(Col-dx,Row+dy,zp) and (z > zp + MDDef.SpireHeight) then inc(NumLower);
       if GetElevMeters(Col+dx,Row-dy,zp) and (z > zp + MDDef.SpireHeight) then inc(NumLower);
       Result := NumLower >= MDDef.SpireNeighborTolerance;
       if Result then begin
          SpireHeightM := 0;
          SpireHeightM := ElevMeters(Col+dx,Row) + ElevMeters(Col-dx,Row) + ElevMeters(Col,Row+dy) + ElevMeters(Col,Row-dy) + ElevMeters(Col+dx,Row+dy) + ElevMeters(Col-dx,Row+dy) + ElevMeters(Col-dx,Row+dy) + ElevMeters(Col+dx,Row-dy);
          SpireHeightM := SpireHeightM / NPts;
          SpireHeightM := z - SpireHeightM;
       end;
    end;
end;



{$IfDef ExGeostats}
{$Else}


function tDEMDataSet.FindLocationOfMaximum(GridLimits: tGridLimits; var xloc,yloc : integer; var LocMax : float32) : boolean;
var
   z   : float32;
   x,y : integer;
begin
   LocMax := -99e39;
   for x := GridLimits.XGridLow to GridLimits.XGridHigh do begin
      for y := GridLimits.YGridLow to GridLimits.YGridHigh do begin
         if GetElevMeters(x,y,z) then begin
            if (z > LocMax) then begin
               LocMax := z;
               xloc := x;
               yloc := y;
            end;
         end;
      end;
   end;
   Result := (LocMax > -99e39);
end;


function tDEMDataSet.FindLocationOfMinimum(GridLimits: tGridLimits; var xloc,yloc : integer; var LocMin : float32) : boolean;
var
   z   : float32;
   x,y : integer;
begin
   LocMin := 99e39;
   for x := GridLimits.XGridLow to GridLimits.XGridHigh do begin
      for y := GridLimits.YGridLow to GridLimits.YGridHigh do begin
         if GetElevMeters(x,y,z) then begin
            if (z < LocMin) then begin
               LocMin := z;
               xloc := x;
               yloc := y;
            end;
         end;
      end;
   end;
   Result := (LocMin < 99e39);
end;


function tDEMDataSet.FindLocationOfMultipleMaxima(GridLimits: tGridLimits; var NPts : integer; var Locations : array of tGridZ) : boolean;
var
   i : integer;

      procedure ReEnterPoints(NPts : integer);
      var
         i : integer;
      begin
         for i := 0 to pred(Npts) do begin
            SetGridElevation(Locations[i].x,Locations[i].y,Locations[i].z);
         end;
      end;

begin
   for i := 0 to pred(Npts) do begin
      if not FindLocationOfMaximum(GridLimits,Locations[i].x,Locations[i].y,Locations[i].z) then begin
         Result := false;
         ReEnterPoints(i);
         NPts := i;
         exit;
      end;
      SetGridMissing(Locations[i].x,Locations[i].y);
   end;
   ReEnterPoints(NPts);
   Result := true;
end;


procedure tDEMDataSet.PointParameters(xgrid,ygrid : float64);
var
   Results,Results2 : tStringList;
   i,Col,Row : integer;
   {$IfDef MultipleCurvatureMethods} PlanCurv,SlopeCurv : float64; {$EndIf}
   Upward,Downward : float64;
   z : float32;
   SlopeAspectRec : tSlopeAspectRec;
   Graph : tThisBaseGraph;
begin
   {$If Defined(TimePointParameters)} WriteLineToDebugFile('tDEMDataSet.PointParameters in'); {$EndIf}
   ShowHourGlassCursor;
   Col := round(xgrid);
   Row := round(ygrid);
   Results := tStringList.Create;
   Results.Add(DEMLocationString(xgrid,ygrid));
   Results.Add('');
   if GetElevMeters(XGrid,YGrid,z) then Results.Add('Elev: ' + RealToString(z,8,2) + ' m');

   if GetSlopeAndAspect(MDDef.SlopeCompute,Col,Row,SlopeAspectRec) then begin
      Results.Add('Slope:' + RealToString(SlopeAspectRec.SlopePercent,7,2) + '%' + RealToString(SlopeAspectRec.SlopeDegree,8,2) + '°');
      Results.Add('Aspect: ' + RealToString(SlopeAspectRec.AspectDirTrue,6,1) + '°');
   end;
   {$If Defined(TimePointParameters)} WriteLineToDebugFile('slope/aspect done'); {$EndIf}


   if RoughnessFromSlopeSTD(Col,Row,3,z) then Results.Add('Roughness 3x3: ' + RealToString(z,8,2) + '%');
   if RoughnessFromSlopeSTD(Col,Row,5,z) then Results.Add('Roughness 5x5: ' + RealToString(z,8,2) + '%');
   if RoughnessFromSlopeSTD(Col,Row,7,z) then Results.Add('Roughness 7x7: ' + RealToString(z,8,2) + '%');
   if RoughnessFromSlopeSTD(Col,Row,9,z) then Results.Add('Roughness 9x9: ' + RealToString(z,8,2) + '%');
   if RoughnessFromSlopeSTD(Col,Row,11,z) then Results.Add('Roughness 11x11: ' + RealToString(z,6,2) + '%');
   {$If Defined(TimePointParameters)} WriteLineToDebugFile('roughness done'); {$EndIf}

   {$If Defined(MultipleCurvatureMethods) and Defined(CurvaturePointParameters)}
      //this one is off by default, since curvature is so messy
      if GetCurvature(round(xgrid),round(ygrid),PlanCurv,SlopeCurv) then begin
         Results.Add('Plan curvature: ' + RealToString(PlanCurv,12,6));
         Results.Add('Slope curvature:' + RealToString(SlopeCurv,12,6));
      end;
     {$If Defined(TimePointParameters)} WriteLineToDebugFile('curvature done'); {$EndIf}
   {$EndIf}

   {$IfDef ExGeostats}
   {$Else}
      {$IfDef MultipleCurvatureMethods}
         //this one is off by default, since curvature is so messy
         if GetEvansParams(Col,Row,MDDef.WoodRegionRadiusPixels,MaxSlp,SlopeCurvature,PlanCurvature,crossc,MaxCurve,MinCurve) then begin
            Results.Add('');
            Results.Add('Evans curvature (Region size=' + IntToStr(MDDef.WoodRegionRadiusPixels) + '):');
            Results.Add('   Plan curvature: ' + RealToString(PlanCurvature,13,6));
            Results.Add('   Slope curvature:' + RealToString(SlopeCurvature,12,6));
            Results.Add('   Cross curvature:' + RealToString(CrossC,12,6));
            Results.Add('   Max curvature: ' + RealToString(MaxCurve,14,6));
            Results.Add('   Min curvature:' + RealToString(MinCurve,14,6));
            {$If Defined(TimePointParameters)} WriteLineToDebugFile('Evans done'); {$EndIf}
         end;
      {$EndIf}

      Results2 := tStringList.Create;
      Graph := Nil;
      if FigureOpenness(Col,Row,MDDef.OpennessBoxRadiusPixels,MDDef.OpennessBoxRadiusPixels,MDDef.OpennessBoxRadiusPixels,Upward,Downward{,Results2},Graph) then begin
         Results.Add('');
         Results.Add('Openness parameters (' + IntToStr(MDDef.OpennessBoxRadiusPixels) + ' pixels)');
         Results.Add('  Upward openness: ' + RealToString(Upward,12,2) + '°');
         Results.Add('  Downward openness:' + RealToString(Downward,12,2) + '°');
         Results.Add('');
         for i := 0 to pred(Results2.Count) do Results.Add('      ' + Results2.Strings[i]);
         Results.Add('');
         {$If Defined(TimePointParameters)} WriteLineToDebugFile('Openness done'); {$EndIf}
      end;
      Results2.Free;

      {$If Defined(PointSSOPointParameters)}
         //this one is off by default, since it is so slow for lidar
         if PointSSOComputations(Col,Row,MDDef.SSOBoxSizeMeters, SSOvars,false,true,false) then  begin
            Results.Add('SSO parameters (' + IntToStr(MDDef.SSOBoxSizeMeters) + ' m)');
            Results.Add('  Points in box: ' + IntToStr(SSOvars.NumPts));
            Results.Add('  Organization ln(s2/s3): ' + RealToString(SSOvars.s2s3,12,2));
            Results.Add('  Organization direction: ' + RealToString(SSOvars.TheDipDirs[3],6,1) + '°');
            Results.Add('  Relief: ' + RealToString(SSOvars.ElevRange,12,2) + ' m');
            Results.Add('  Region average elev: ' + RealToString(SSOvars.AvgElev,12,2) + ' m');
            Results.Add('  Region elev std dev: ' + RealToString(SSOvars.StdDevElev,12,2));
            Results.Add('  Region max slope: ' + RealToString(100*SSOvars.MaxSlope,12,2) + '%');
            Results.Add('  Roughness factor: ' + RealToString(SSOvars.RoughnessFactor,8,3));
            {$If Defined(TimePointParameters)} WriteLineToDebugFile('SSO done'); {$EndIf}
         end;
      {$EndIf}
   {$EndIf}
   ModalStringListDisplay(Results,'Point parameters');
   ShowDefaultCursor;
   {$If Defined(TimePointParameters)} WriteLineToDebugFile('tDEMDataSet.PointParameters out'); {$EndIf}
end;



