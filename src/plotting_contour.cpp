/***************************************************************************
                       plotting_contour.cpp  -  GDL routines for contour
                             -------------------
    begin                : July 22 2002
    copyright            : (C) 2002-2011 by Marc Schellens et al.
    email                : m_schellens@users.sf.net
 ***************************************************************************/

/***************************************************************************
 *                                                                         *
 *   This program is free software; you can redistribute it and/or modify  *
 *   it under the terms of the GNU General Public License as published by  *
 *   the Free Software Foundation; either version 2 of the License, or     *
 *   (at your option) any later version.                                   *
 *                                                                         *
 ***************************************************************************/

#include "includefirst.hpp"
#include "dinterpreter.hpp"
#include "plotting.hpp"
#include "math_utl.hpp"
#include "contourHelper/ofxContourPlot.cpp"
#include "contourHelper/ListContour.cpp"
#define LABELOFFSET 0.003
#define LABELSPACING 0.4
#define OVERSAMPLING 12

static DDouble minmin = std::numeric_limits<PLFLT>::min();
static DDouble maxmax = std::numeric_limits<PLFLT>::max();

class myContour: public  CListContour
{
public:
  myContour() : CListContour() {}
  ~myContour(){}
  void SetXYCoordFun(void (*_m_xyCoordinateFunc)(double &x, double &y)){m_xyCoordinateFunc=_m_xyCoordinateFunc;}
private:
  void (*m_xyCoordinateFunc)(double &x, double &y); // function to retrieve 'good' world xy coordinate
  virtual void GetWorldXYi(double &x, double &y) const {
    (*m_xyCoordinateFunc)(x,y);}
};

namespace lib {

  using namespace std;

  // shared parameter
  bool xLog;
  bool yLog;
  bool zLog;

  void myrecordingfunction(PLFLT x, PLFLT y, PLFLT *xt, PLFLT *yt, PLPointer data) {
    *xt = x;
    *yt = y;
    fprintf(stderr, "x=%f,y=%f\n", x, y);
  }
  //kept out of object vaguely because plplot is in C, but should not be the case.

  PLINT doIt(PLFLT x, PLFLT y) {
    if (xLog && x <= 0) return 0;
    if (yLog && y <= 0) return 0;
    return 1;
  }

  //very bad use of static pointers but I do not want to rewrite the base objects.
  static PLFLT * contourable;
  static SizeT M,N;
  static DLong multx,multy;
  static DDoubleGDL* currentXVal;
  static DDoubleGDL* currentYVal;

  // for filled contours, close contours here on map limits, using a different sampling.
  // Transpose GDL array in the process, as CContour explores a C colmajor array
  double fieldFunctionForFill(double x, double y) {
  if (x < 0) return -1E12; if (x > M-1) return -1E12;
  if (y < 0) return -1E12; if (y > N-1) return -1E12;
  int i=x; 
  int j=y; 
  double A=contourable[N*i+j];
  double B=contourable[N*(i+1)+j];
  double C=contourable[N*i+j+1];
  double D=contourable[N*(i+1)+j+1];
  double dx = (x - i);
  double dy = (y - j);
  double ab = A * (1 - dx) + B * dx;
  double cd = C * (1 - dx) + D * dx;
  double ret=ab * (1 - dy) + cd * dy;
  return ret;
  }

  // for line contours
  // Transpose GDL array in the process, as CContour explores a C colmajor array
  double fieldFunctionForContour(double x, double y) {
    int i = x;
    if (i >= M - 1) i = M - 2;
    int j = y;
    if (j >= N - 1) j = N - 2;
    double A = contourable[N * i + j];
    double B = contourable[N * (i + 1) + j];
    double C = contourable[N * i + j + 1];
    double D = contourable[N * (i + 1) + j + 1];
    double dx = (x - i);
    double dy = (y - j);
    double ab = A * (1 - dx) + B * dx;
    double cd = C * (1 - dx) + D * dx;
    double ret = ab * (1 - dy) + cd * dy;
//    std::cerr<<x<<","<<y<<": ret="<<ret<<std::endl;
    return ret;
  }
  
  void drawContour(int i, const double **x, const double **y, const int *nelem){
    for (int j=0; j<i; ++j)  plline( nelem[j],  x[j] , y[j] );
}
  void CellFillContour(int i, const double **x, const double **y, const int *nelem){
    plfill_paths( i,  x , y, nelem );
  }

  void drawPlot(int i, int j, int h, int k, int l) {
    PLFLT x[2], y[2];
    x[0] = j;
    x[1] = k;
    y[0] = h;
    y[1] = l;
    for (int z=0; z<2; ++z) {x[z]/=(M*multx);y[z]/=(N*multy);}
    plline(2, x, y);
  }
  
  class contour_call : public plotting_routine_call {
    DDoubleGDL *zVal, *yVal, *xVal;
    Guard<BaseGDL> xval_guard, yval_guard, zval_guard, p0_guard;
    DDoubleGDL *yValIrregularCase, *xValIrregularCase;
    SizeT xEl, yEl, zEl, ixEl, iyEl;
    DDouble xStart, xEnd, yStart, yEnd, zStart, zEnd;
    DDouble minVal, maxVal;
    bool isLog=false;
    bool overplot=false, nodata=false;
    DLongGDL *color, *contour_colors, *labels, *style;
    DFloatGDL* thick;
    Guard<BaseGDL> colors_guard, thick_guard, labels_guard, style_guard;
    DFloatGDL *spacing, *orientation;
    Guard<BaseGDL> spacing_guard, orientation_guard;
    bool doT3d = false;
    bool flat3d = false;
    bool irregular;
    bool iso;
    DDouble zValue;
    bool hasMinVal, hasMaxVal;
    bool recordPath;
    myContour contouring;
    bool noerase;

  public:
    static void XYIdentity(double &x, double &y){ //interpolate x (fractional pixels) on world X
//      static unsigned sxTag = SysVar::X()->Desc()->TagIndex("S");
//      DDouble *sx= &(*static_cast<DDoubleGDL*>(SysVar::X()->GetTag(sxTag, 0)))[0];
//      static unsigned syTag = SysVar::Y()->Desc()->TagIndex("S");
//      DDouble *sy= &(*static_cast<DDoubleGDL*>(SysVar::Y()->GetTag(syTag, 0)))[0];
//      x = sx[0] + sx[1] * x;
//      y = sy[0] + sy[1] * y;
    }
    static void XY1D(double &x, double &y){ //interpolate x (fractional pixels) on world X
//      static unsigned sxTag = SysVar::X()->Desc()->TagIndex("S");
//      DDouble *sx= &(*static_cast<DDoubleGDL*>(SysVar::X()->GetTag(sxTag, 0)))[0];
//      static unsigned syTag = SysVar::Y()->Desc()->TagIndex("S");
//      DDouble *sy= &(*static_cast<DDoubleGDL*>(SysVar::Y()->GetTag(syTag, 0)))[0];

      int i=x; if (i>=M-1) i=M-2;
      double dx = (x - i);
      double retx= (1-dx)*(*currentXVal)[i]+dx*(*currentXVal)[i+1];
      int j=y; if (j>=N-1) j=N-2;
      double dy = (y - j);
      double rety= (1-dy)*(*currentYVal)[j]+dy*(*currentYVal)[j+1];
      x = retx;//sx[0] + sx[1] * retx;
      y = rety;//sy[0] + sy[1] * rety;
    }
    static void XY2D(double &x, double &y){
//      static unsigned sxTag = SysVar::X()->Desc()->TagIndex("S");
//      DDouble *sx= &(*static_cast<DDoubleGDL*>(SysVar::X()->GetTag(sxTag, 0)))[0];
//      static unsigned syTag = SysVar::Y()->Desc()->TagIndex("S");
//      DDouble *sy= &(*static_cast<DDoubleGDL*>(SysVar::Y()->GetTag(syTag, 0)))[0];
      int i=x; if (i>=M-1) i=M-2;
      int j=y; if (j>=N-1) j=N-2;
      double A=(*currentXVal)[i+M*j];
      double B=(*currentXVal)[i+1+M*j];
      double C=(*currentXVal)[i+M*(j+1)];
      double D=(*currentXVal)[i+1+M*(j+1)];
      double dx = (x - i);
      double dy = (y - j);
      double ab = A * (1 - dx) + B * dx;
      double cd = C * (1 - dx) + D * dx;
      double retx=ab * (1 - dy) + cd * dy;
      A=(*currentYVal)[i+M*j];
      B=(*currentYVal)[i+1+M*j];
      C=(*currentYVal)[i+M*(j+1)];
      D=(*currentYVal)[i+1+M*(j+1)];
      dx = (x - i);
      dy = (y - j);
      ab = A * (1 - dx) + B * dx;
      cd = C * (1 - dx) + D * dx;
      double rety=ab * (1 - dy) + cd * dy;
      x = retx;//sx[0] + sx[1] * retx;
      y = rety;//sy[0] + sy[1] * rety;
    }

  private:

    bool handle_args(EnvT* e) {
      //T3D ?
      doT3d = T3Denabled(e); //should check !P.T is OK 
      zValue = std::numeric_limits<DDouble>::quiet_NaN(); //NAN = no zValue?
      static int zvIx = e->KeywordIx("ZVALUE");
      if (doT3d && e->KeywordPresent(zvIx)) {
        e->AssureDoubleScalarKWIfPresent(zvIx, zValue);
        zValue = min(zValue, ZVALUEMAX); //to avoid problems with plplot
        zValue = max(zValue, 0.0);
        flat3d = true;
      }

      static int irregIx = e->KeywordIx("IRREGULAR");
      irregular = e->KeywordSet(irregIx);

      // in all cases, we have to exit here
      if (nParam() == 2 || nParam() > 3) {
        e->Throw("Incorrect number of arguments.");
      }
      if (irregular && nParam()==2) e->Throw("Incorrect number of arguments.");
      if (nParam() > 0) {
        // By testing here using EquivalentRank() we avoid computing zval if there was a problem.
        // AC 2018/04/24
        // a sub-array like: a=RANDOMU(seed, 3,4,5) & (this procedure name), a[1,*,*]
        // should be OK ...
        if (irregular) {} else if ((e->GetNumericArrayParDefined(0))->EquivalentRank() != 2) e->Throw("Array must have 2 dimensions: " + e->GetParString(0));
      }

      if (nParam() == 1) {
        BaseGDL* p0 = e->GetNumericArrayParDefined(0)->Transpose(NULL);
        p0_guard.Init(p0); // delete upon exit

        zVal = static_cast<DDoubleGDL*> (p0->Convert2(GDL_DOUBLE, BaseGDL::COPY));
        zval_guard.Init(zVal); // delete upon exit

        xEl = zVal->Dim(1);
        yEl = zVal->Dim(0);

        xVal = new DDoubleGDL(dimension(xEl), BaseGDL::INDGEN);
        xval_guard.Init(xVal); // delete upon exit
        yVal = new DDoubleGDL(dimension(yEl), BaseGDL::INDGEN);
        yval_guard.Init(yVal); // delete upon exit
        contouring.SetXYCoordFun(XYIdentity);
      }

      if (nParam() == 3) {
       //ZVal will be treated as 1 dim array and X and Y must have the same number of elements.
        BaseGDL* p0 = e->GetNumericArrayParDefined(0)->Transpose(NULL);
        p0_guard.Init(p0); // delete upon exit

        zVal = static_cast<DDoubleGDL*> (p0->Convert2(GDL_DOUBLE, BaseGDL::COPY));
        zval_guard.Init(zVal); // delete upon exit
        if (irregular) {
 
          xValIrregularCase = e->GetWriteableParAs< DDoubleGDL>(1);
          yValIrregularCase = e->GetWriteableParAs< DDoubleGDL>(2);

          if (xValIrregularCase->N_Elements() != zVal->N_Elements())
            e->Throw("X, Y, or Z array dimensions are incompatible.");
          if (yValIrregularCase->N_Elements() != zVal->N_Elements())
            e->Throw("X, Y, or Z array dimensions are incompatible.");
          xEl = xValIrregularCase->N_Elements();
          yEl = yValIrregularCase->N_Elements(); //all points inside
          xVal = xValIrregularCase;
          yVal = yValIrregularCase; //for the time being, will be update later
        } else {
          xVal = e->GetWriteableParAs< DDoubleGDL>(1);
          yVal = e->GetWriteableParAs< DDoubleGDL>(2);
          //filter out incompatible ranks >2 or ==0
          if (xVal->Rank() > 2)
            e->Throw("X, Y, or Z array dimensions are incompatible.");
          if (yVal->Rank() > 2)
            e->Throw("X, Y, or Z array dimensions are incompatible.");
          if (xVal->Rank() == 0 || yVal->Rank() == 0)
            e->Throw("X, Y, or Z array dimensions are incompatible.");
          //filter out incompatible 1D dimensions
          if (xVal->Rank() == 1) {
            xEl = xVal->Dim(0);
            if (xEl != zVal->Dim(1))
              e->Throw("X, Y, or Z array dimensions are incompatible.");
        contouring.SetXYCoordFun(XY1D);
          }
          if (yVal->Rank() == 1) {
            yEl = yVal->Dim(0);
            if (yEl != zVal->Dim(0))
              e->Throw("X, Y, or Z array dimensions are incompatible.");
          }
          //filter out incompatible 2D dimensions
          if (xVal->Rank() == 2) {
            xEl = xVal->Dim(0);
            if ((xVal->Dim(0) != zVal->Dim(1))&&(xVal->Dim(1) != zVal->Dim(0)))
              e->Throw("X, Y, or Z array dimensions are incompatible.");
        contouring.SetXYCoordFun(XY2D);
          }
          if (yVal->Rank() == 2) {
            yEl = yVal->Dim(1);
            if ((yVal->Dim(0) != zVal->Dim(1))&&(yVal->Dim(1) != zVal->Dim(0)))
              e->Throw("X, Y, or Z array dimensions are incompatible.");
          }
          // But if X is 2D and Y is 1D (or reciprocally), we need to promote the 1D to 2D since this is supported by IDL
          if (xVal->Rank() == 1 && yVal->Rank() == 2) {
            DDoubleGDL* xValExpanded = new DDoubleGDL(zVal->Dim(), BaseGDL::NOZERO);
            SizeT k = 0;
            for (SizeT j = 0; j < zVal->Dim(1); ++j) for (SizeT i = 0; i < zVal->Dim(0); ++i) (*xValExpanded)[k++] = (*xVal)[i];
            xval_guard.Init(xValExpanded); // delete upon exit
            xVal = xValExpanded;
            contouring.SetXYCoordFun(XY2D);
          } else if (xVal->Rank() == 2 && yVal->Rank() == 1) {
            DDoubleGDL* yValExpanded = new DDoubleGDL(zVal->Dim(), BaseGDL::NOZERO);
            SizeT k = 0;
            for (SizeT j = 0; j < zVal->Dim(1); ++j) for (SizeT i = 0; i < zVal->Dim(0); ++i) (*yValExpanded)[k++] = (*yVal)[j];
            xval_guard.Init(yValExpanded); // delete upon exit
            yVal = yValExpanded;
            contouring.SetXYCoordFun(XY2D);
          }
//          //if there is a projection, we can use the irregular case, see:
//          bool mapSet = false;
//          get_mapset(mapSet);
//          if (mapSet) {
//            //if x and y are monodim, create a 2d mesh
//            if (xVal->Rank() == 1) { // so Y is 1 also
//              xValIrregularCase=new DDoubleGDL(xEl*yEl, BaseGDL::NOZERO);
//              yValIrregularCase=new DDoubleGDL(xEl*yEl, BaseGDL::NOZERO);
//              SizeT k=0;
//              for (SizeT j = 0; j < yEl; ++j) for (SizeT i = 0; i < xEl; ++i) 
//              { 
//                (*xValIrregularCase)[k] = (*xVal)[i];
//                (*yValIrregularCase)[k++] = (*yVal)[j];
//              }
//              irregular = true;
//            }
//            //else just say X and Y are the irregularcase
//            else {
//              xValIrregularCase=xVal;
//              yValIrregularCase=yVal;
//              irregular = true;
//            }
//          }        

        }
      }

      xLog = false;
      yLog = false;
      zLog = false;

      // handle Log options passing via Keywords
      // note: undocumented keywords [xyz]type still exist and
      // have priority on [xyz]log !
      static int xLogIx = e->KeywordIx("XLOG");
      static int yLogIx = e->KeywordIx("YLOG");
      static int zLogIx = e->KeywordIx("ZLOG");
      if (e->KeywordPresent(xLogIx)) xLog = e->KeywordSet(xLogIx);
      if (e->KeywordPresent(yLogIx)) yLog = e->KeywordSet(yLogIx);
      if (e->KeywordPresent(zLogIx)) zLog = e->KeywordSet(zLogIx);

      // note: undocumented keywords [xyz]type still exist and
      // have priority on [xyz]log ! In fact, it is the modulo (1, 3, 5 ... --> /log)   
      static int xTypeIx = e->KeywordIx("XTYPE");
      static int yTypeIx = e->KeywordIx("YTYPE");
      // ztype does not exist in IDL
      static int xType, yType;
      if (e->KeywordPresent(xTypeIx)) {
        e->AssureLongScalarKWIfPresent(xTypeIx, xType);
        if ((xType % 2) == 1) xLog = true;
        else xLog = false;
      }
      if (e->KeywordPresent(yTypeIx)) {
        e->AssureLongScalarKWIfPresent(yTypeIx, yType);
        if ((yType % 2) == 1) yLog = true;
        else yLog = false;
      }

      isLog = false;
      if (xLog || yLog) isLog = true;

      GetMinMaxVal(xVal, &xStart, &xEnd);
      GetMinMaxVal(yVal, &yStart, &yEnd);
      //XRANGE and YRANGE overrides all that, but  Start/End should be recomputed accordingly
      DDouble xAxisStart, xAxisEnd, yAxisStart, yAxisEnd;
      bool setx = gdlGetDesiredAxisRange(e, XAXIS, xAxisStart, xAxisEnd);
      bool sety = gdlGetDesiredAxisRange(e, YAXIS, yAxisStart, yAxisEnd);
      if (setx && sety) {
        xStart = xAxisStart;
        xEnd = xAxisEnd;
        yStart = yAxisStart;
        yEnd = yAxisEnd;
      } else if (sety) {
        yStart = yAxisStart;
        yEnd = yAxisEnd;
      } else if (setx) {
        xStart = xAxisStart;
        xEnd = xAxisEnd;
        //must compute min-max for other axis!
        {
          gdlDoRangeExtrema(xVal, yVal, yStart, yEnd, xStart, xEnd, false);
        }
      }
      // z range
      minVal = maxVal = 0;
      GetMinMaxVal(zVal, &minVal, &maxVal);
      zStart = minVal;
      zEnd = maxVal;
      bool setz = gdlGetDesiredAxisRange(e, ZAXIS, zStart, zEnd);

      //minVal and maxVal are values to make the contours
      static int MIN_VALUE = e->KeywordIx("MIN_VALUE");
      static int MAX_VALUE = e->KeywordIx("MAX_VALUE");
      hasMinVal = e->KeywordPresent(MIN_VALUE);
      hasMaxVal = e->KeywordPresent(MAX_VALUE);
      e->AssureDoubleScalarKWIfPresent(MIN_VALUE, minVal);
      e->AssureDoubleScalarKWIfPresent(MAX_VALUE, maxVal);

      return false; //do not abort
    }

  private:

    bool prepareDrawArea(EnvT* e, GDLGStream* actStream) {
      //OVERPLOT: get stored range values instead to use them!
      static int overplotKW = e->KeywordIx("OVERPLOT");
      overplot = e->KeywordSet(overplotKW);
      if (overplot) {
        //get DATA limits (not necessary CRANGE, see AXIS / SAVE behaviour!)
        GetCurrentUserLimits(xStart, xEnd, yStart, yEnd);
      } else {

        //ISOTROPIC
        static int ISOTROPIC = e->KeywordIx("ISOTROPIC");
        iso = e->BooleanKeywordSet(ISOTROPIC);
        // background BEFORE next plot since it is the only place plplot may redraw the background...
        gdlSetGraphicsBackgroundColorFromKw(e, actStream);
        //start a plot
        gdlNextPlotHandlingNoEraseOption(e, actStream); //NOERASE
        //we need to know if NEORASE was acive
        static int NOERASE=e->KeywordIx("NOERASE");
        noerase= e->KeywordSet(NOERASE);

        //Box adjustement:
        gdlAdjustAxisRange(e, XAXIS, xStart, xEnd, xLog);
        gdlAdjustAxisRange(e, YAXIS, yStart, yEnd, yLog);
        gdlAdjustAxisRange(e, ZAXIS, zStart, zEnd, zLog);


        if (xLog && xStart <= 0.0) Warning("CONTOUR: Infinite x plot range.");
        if (yLog && yStart <= 0.0) Warning("CONTOUR: Infinite y plot range.");
        if (zLog && zStart <= 0.0) Warning("CONTOUR: Infinite z plot range.");

        // viewport and world coordinates
        // set the PLOT charsize before setting viewport (margin depend on charsize)
        gdlSetPlotCharsize(e, actStream);
        zValue = gdlSetViewPortAndWorldCoordinates(e, actStream, xStart, xEnd, xLog, yStart, yEnd, yLog, zStart, zEnd, zLog, zValue, iso);

// axis will be drawn after contour
//        if (doT3d) gdlStartT3DMatrixDriverTransform(actStream, zValue); //call for driver to perform special transform for all further drawing
//
//        //current pen color...
//        gdlSetGraphicsForegroundColorFromKw(e, actStream);
//        gdlBox(e, actStream, xStart, xEnd, xLog, yStart, yEnd, yLog);
//
//        if (doT3d) gdlStop3DDriverTransform(actStream);
      }

// no need to switch to normalized coordinates here. avoids unnecessary conversions.
//      if (gdlSwitchToClippedNormalizedCoordinates(e, actStream, true)) return true; //avoid vpor problems due to gdlBox

      return false;
    }

  private:

    void applyGraphics(EnvT* e, GDLGStream* actStream) {
      static int nodataIx = e->KeywordIx("NODATA");
      if (e->KeywordSet(nodataIx)) return; //will perform post_call

      // we need to define the NaN value
      DStructGDL *Values = SysVar::Values(); //MUST NOT BE STATIC, due to .reset 
      static DDouble d_nan = (*static_cast<DDoubleGDL*> (Values->GetTag(Values->Desc()->TagIndex("D_NAN"), 0)))[0];

      //We could RECORD PATH this way. Not developed since PATH_INFO seems not to be used
      static int pathinfoIx = e->KeywordIx("PATH_INFO");
      static int pathxyIx = e->KeywordIx("PATH_XY");
      recordPath = (e->KeywordSet(pathinfoIx) || e->KeywordSet(pathxyIx));
      if (recordPath) {
        Warning("PATH_INFO, PATH_XY not yet supported, (FIXME)");
        recordPath = false;
      }

      static int colorIx = e->KeywordIx("COLOR");
      bool doColor = false;
      if (e->GetKW(colorIx) != NULL) {
        color = e->GetKWAs<DLongGDL>(colorIx);
        doColor = true;
      }

      //properties
      if (!doColor || color->N_Elements() == 1) {
        //if no KW or only 1 color, no need to complicate things
        gdlSetGraphicsForegroundColorFromKw(e, actStream); //COLOR
        doColor = false;
      } else if (color->N_Elements() > 1) e->Throw("Expression must be a scalar or 1 element array in this context:" + e->GetString(colorIx));

      gdlSetPenThickness(e, actStream); //THICK

      // labeling
      // initiated by /FOLLOW.
      // C_ANNOTATION=vector of strings:  strings replace the default numerical values. Implies FOLLOW. Impossible with PLPLOT!
      // C_CHARSIZE. IDL doc false: c_charsize independent from /CHARSIZE. Charsize should be 3/4 size of AXIS LABELS,
      // but in fact c_charsize is independent from all [XYZ]charsize setups. Implies FOLLOW.
      // C_CHARTHICK Implies FOLLOW.
      // C_COLORS=vector, (eventually converted to integer), give color index. repeated if less than contours.
      // C_LABELS=vector of 0 and 1 (float, double, int) . Implies FOLLOW.
      // C_LINESTYLE =vector of linestyles. Defaults to !P.LINESTYLE
      // C_ORIENTATION = vector of angles of lines to  FILL (needs FILL KW) .
      // C_SPACING= vector of spacing in CENTIMETRES of lines to  FILL (needs FILL KW) .
      // if C_SPACING and C_ORIENTATION absent, FILL will do a solid fill .
      // C_THICK=vector of thickness. repeated if less than contours. defaults to !P.THICK or THICK

      static int FOLLOW = e->KeywordIx("FOLLOW");
      static int C_ANNOTATION = e->KeywordIx("C_ANNOTATION");
      static int C_CHARSIZE = e->KeywordIx("C_CHARSIZE");
      static int C_CHARTHICK = e->KeywordIx("C_CHARTHICK");
      static int C_LABELS = e->KeywordIx("C_LABELS");
      bool dolabels = false;
      static int FILL = e->KeywordIx("FILL");
      static int CELL_FILL = e->KeywordIx("CELL_FILL"); //actually our hatched filling IS CELL_FILLING 
      static int C_SPACING = e->KeywordIx("C_SPACING");
      bool dospacing = false;
      static int C_ORIENTATION = e->KeywordIx("C_ORIENTATION");
      bool doori = false;
      bool label = (e->KeywordSet(FOLLOW) || e->KeywordSet(C_CHARSIZE) || e->KeywordSet(C_CHARTHICK) || e->KeywordSet(C_LABELS) || e->KeywordSet(C_ANNOTATION));
      bool fill = (e->KeywordSet(FILL) || e->KeywordSet(CELL_FILL) || e->KeywordPresent(C_SPACING) || e->KeywordPresent(C_ORIENTATION));
      bool cellfill = (e->KeywordSet(CELL_FILL));
      if (fill) label = false; //mutually exclusive
      if (recordPath) {
        fill = true;
      }

      // managing the levels list OR the nlevels value
      // LEVELS=vector_of_values_in_increasing_order
      // NLEVELS=[1..60]
      DDouble cmax, cmin;
      cmin = zStart;
      cmax = zEnd;
      PLINT nlevel=0;
      PLFLT *clevel=NULL;
      ArrayGuard<PLFLT> clevel_guard;
      static int levelsix = e->KeywordIx("LEVELS");
      BaseGDL* b_levels = e->GetKW(levelsix);
      if (b_levels != NULL) {
        DDoubleGDL* d_levels = e->GetKWAs<DDoubleGDL>(levelsix);
        nlevel = d_levels-> N_Elements();
        clevel = (PLFLT *) &(*d_levels)[0];
        // are the levels ordered ?
        for (SizeT i = 1; i < nlevel; i++) {
          if (clevel[i] <= clevel[i - 1])
            e->Throw("Contour levels must be in increasing order.");
        }
      } else {
        PLFLT zintv;
        static int NLEVELS = e->KeywordIx("NLEVELS");
        if (e->KeywordSet(NLEVELS)) {
          DLong l_nlevel = nlevel; // GCC 3.4.4 needs that
          e->AssureLongScalarKWIfPresent(NLEVELS, l_nlevel);
          nlevel = l_nlevel;
          if (nlevel < 0) nlevel = 2; //as IDL
          if (nlevel == 0) nlevel = 3; //idem
          zintv = (cmax - cmin) / (nlevel + 1);
        } else {
          zintv = AutoTickIntv(cmax - cmin, true); //zintv never null.
          nlevel = (PLINT) floor((cmax - cmin) / zintv);
          if (nlevel <= 0) nodata = true; else nodata=false; //yes, happens if image has constant value...
        }
        if (fill) {
          nlevel = nlevel + 1;
        }
        clevel = new PLFLT[nlevel];
        clevel_guard.Reset(clevel);
        //IDL does this:

        if (zLog) for (SizeT i = 1; i <= nlevel; i++) clevel[i - 1] = pow(10.0, (zintv * i + cmin));
        else for (SizeT i = 1; i <= nlevel; i++) clevel[i - 1] = zintv * i + cmin;
      }

      // set label params always since they are not forgotten by plplot.'label' tells if they should be used.
      // IDL default: 3/4 of the axis charsize (CHARSIZE keyword or !P.CHARSIZE)
      // PlPlot default: .3
      // should be: DFloat label_size=.75*actStream->charScale(); however IDL doc false (?).
      DFloat label_size = 0.9; //IDL behaviour, IDL doc is false, label of contours is not 3/4 of !P.CHARSIZE or CHARSIZE
      if (e->KeywordSet(C_CHARSIZE)) e->AssureFloatScalarKWIfPresent(C_CHARSIZE, label_size);
      DFloat label_thick = 1;
      if (e->KeywordSet(C_CHARTHICK)) e->AssureFloatScalarKWIfPresent(C_CHARTHICK, label_thick);
//      actStream->setcontlabelformat(4, 3);

      bool scalable=actStream->HasScalablePixels();
      // get a hint of possible sampling sizes based on actual size on device (in device coordinates)
      PLFLT* save_region = gdlGetRegion(); 
      DLong xsize = (DLong) ((save_region[2] - save_region[0]) * actStream->xPageSize());
      DLong ysize = (DLong) ((save_region[3] - save_region[1]) * actStream->yPageSize());

      // PLOT ONLY IF NODATA=0
      if (!nodata) {
        if (irregular) {
          //x-y ranges:
          DDouble xmin, xmax, ymin, ymax;
          //if projection active, convert pairs
          SelfProjectXY(xValIrregularCase, yValIrregularCase);
          SizeT nEl=xValIrregularCase->N_Elements();
          GetMinMaxVal(xValIrregularCase, &xmin, &xmax);
          GetMinMaxVal(yValIrregularCase, &ymin, &ymax);
          if (!isfinite(xmin)||!isfinite(xmax)||!isfinite(ymin)||!isfinite(ymax)) return; //possible leak
          //filter out z values where x or y is nan
          SizeT finalSize=0;
          for (SizeT i = 0; i < nEl; ++i) if (isfinite((*xValIrregularCase)[i]) && isfinite((*yValIrregularCase)[i])) finalSize++;
          if (finalSize != nEl) {
            DDoubleGDL* newxValIrregularCase= new DDoubleGDL(finalSize,BaseGDL::NOZERO);
            DDoubleGDL* newyValIrregularCase= new DDoubleGDL(finalSize,BaseGDL::NOZERO);
            DDoubleGDL* newzVal= new DDoubleGDL(finalSize,BaseGDL::NOZERO);
            SizeT k=0;
            for (SizeT i = 0; i < nEl; ++i) if (isfinite((*xValIrregularCase)[i]) && isfinite((*yValIrregularCase)[i])) {
              (*newxValIrregularCase)[k]=(*xValIrregularCase)[i];
              (*newyValIrregularCase)[k]=(*yValIrregularCase)[i];
              (*newzVal)[k]=(*zVal)[i];
              k++;
            }
            //TODO: insure we recover the loss memory of this:
            xValIrregularCase=newxValIrregularCase;
            yValIrregularCase=newyValIrregularCase;
            zVal=newzVal;
            nEl=finalSize;
          }
          // find a good compromise for default size of gridded contourable...
          ixEl = max(51.0, 2 * sqrt((double) nEl) + 1); //preferably odd
          iyEl = max(51.0, 2 * sqrt((double) nEl) + 1);
          ixEl = ixEl < xsize ? ixEl : xsize; //no more than pixels on screen!
          iyEl = iyEl < ysize ? iyEl : ysize;
          xVal = new DDoubleGDL(dimension(ixEl), BaseGDL::NOZERO);
          yVal = new DDoubleGDL(dimension(iyEl), BaseGDL::NOZERO);
          for (SizeT i = 0; i < ixEl; ++i) (*xVal)[i] = xmin + i * (xmax - xmin) / ixEl;
          for (SizeT i = 0; i < iyEl; ++i) (*yVal)[i] = ymin + i * (ymax - ymin) / iyEl;
          int griddataIx = e->Interpreter()->GetFunIx("GRIDDATA");
          if (griddataIx < 0) e->Throw("internal error in CONTOUR, please report");
          // GDL magick
          EnvUDT* newEnv = new EnvUDT(NULL, funList[griddataIx], NULL);
          // add parameters
          DLongGDL* theDimension=new DLongGDL(dimension(2)); (* theDimension)[0]=ixEl; (* theDimension)[1]=iyEl;
          newEnv->SetNextPar(xValIrregularCase);
          newEnv->SetNextPar(yValIrregularCase);
          newEnv->SetNextPar(zVal);
          newEnv->SetKeyword("DIMENSION",theDimension);
          bool mapSet = false;
          get_mapset(mapSet);
          if (mapSet) newEnv->SetKeyword("SPHERE",new DLongGDL(1));
          if (mapSet) newEnv->SetKeyword("DEGREES",new DLongGDL(1));
          BaseGDL::interpreter->CallStack().push_back(newEnv);
          // make the call
          DDoubleGDL* res = (DDoubleGDL*)BaseGDL::interpreter->call_fun(funList[ griddataIx]->GetTree());
          BaseGDL::interpreter->CallStack().pop_back();
          // very bad c++: will pass contourable and its dimensions without object.
          M=ixEl; N=iyEl;
          contourable=(PLFLT*)malloc(M*N*sizeof(PLFLT));
          for (SizeT i = 0; i < M*N; ++i) {
            PLFLT v = (*res)[i];
            if (!isfinite(v)) v = minmin; //new algorithm will crash with NANs in any case //(fill) ? minmin : d_nan; //note: nan regions could eventually be filled.
            if (hasMinVal && v < minVal) v = minmin; //(fill) ? minmin : d_nan;
            if (hasMaxVal && v > maxVal) v = minmin; //(fill) ? maxmax : d_nan;
            contourable[i] = v;
          }
        } else {
          // very bad c++: will pass contourable and its dimensions without object.
          M=xEl; N=yEl;
          contourable=(PLFLT*)malloc(M*N*sizeof(PLFLT));
            for (SizeT i = 0; i < M*N; ++i) {
              PLFLT v = (*zVal)[i];
              if (!isfinite(v)) v = minmin; //new algorithm will crash with NANs in any case //(fill) ? minmin : d_nan; //note: nan regions could eventually be filled.
              if (hasMinVal && v < minVal) v = minmin; //(fill) ? minmin : d_nan;
              if (hasMaxVal && v > maxVal) v = minmin; //(fill) ? maxmax : d_nan;
              contourable[i] = v;
            }
        }

        multx=OVERSAMPLING;
        multy=OVERSAMPLING;

        // define the input function for the contour plot. No need to oversample more than the number of output pixels/2.
        if (M*multx > xsize/2) {float c=(float)xsize/(float)(2*multx*M); multx=MAX(2, c*multx); }
        if (N*multy > ysize/2) {float c=(float)ysize/(float)(2*multy*N); multy=MAX(2, c*multy); }
        if (fill) {
          contouring.SetFieldFcn(fieldFunctionForFill);
          double plimits[4]={-1,double(M),-1,double(N)};
          contouring.SetLimits(plimits);
          contouring.SetFirstGrid(M+1,N+1);
          contouring.SetSecondaryGrid(multx*(M+1),multy*(N+1));
        } else {
          contouring.SetFieldFcn(fieldFunctionForContour);
          double plimits[4]={0,double(M-1),0,double(N-1)};
          contouring.SetLimits(plimits);
          contouring.SetFirstGrid(M-1,N-1);
          contouring.SetSecondaryGrid(multx*(M-1),multy*(N-1));
        }
        // define the function that will draw the contour-plot
        // contouring.SetDrawFcn(drawPlot); //no -only for CCountour object
        // sampling size of input function
        // this is the drawing resolution of the plot generated
        // set the number of contour planes 
        std::vector<double> levelsVect(nlevel);
        for (unsigned int i = 0; i < levelsVect.size(); i++) {
          levelsVect[i] = clevel[i];
        }
        contouring.SetPlanes(levelsVect);
        contouring.Generate(); //makes vectors of contours, in fractions of contourable map pixels.
        contouring.SimplifyContours(1e-5); //use if necessary...
        //assign  currentXVal and currentYVal for final conversion of contour units (fractional pixels) to world coordinates.
        currentXVal=xVal;
        currentYVal=yVal;
//        //Good place for conversion to normed values
//        COORDSYS coordinateSystem = DATA;
//        SelfConvertToNormXY(xVal, xLog, yVal, yLog, coordinateSystem); //DATA

        if (flat3d) {
          gdlStartT3DMatrixDriverTransform(actStream, zValue); //call for driver to perform special transform for all further drawing. No further 3D case as everyting is handled by the driver.
          doT3d = false;
        } // else we have to do it ourselves for each contour

        //Contour Colors.
        DStructGDL* pStruct = SysVar::P(); //MUST NOT BE STATIC, due to .reset 
        static int c_colorsIx = e->KeywordIx("C_COLORS");
        bool doContourColors = false;
        // Get decomposed value for colors
        DLong decomposed = GraphicsDevice::GetDevice()->GetDecomposed();
        if (e->GetKW(c_colorsIx) != NULL) {
          contour_colors = e->GetKWAs<DLongGDL>(c_colorsIx);
          doContourColors = true;
        } else {
          // Get COLOR from PLOT system variable
          contour_colors = new DLongGDL(1, BaseGDL::NOZERO);
          colors_guard.Init(contour_colors); // delete upon exit
          contour_colors = static_cast<DLongGDL*> (pStruct->GetTag(pStruct->Desc()->TagIndex("COLOR"), 0));
          doContourColors = false;
        }
        //treat decomposed problem here (simpler: colors for table 0 will already be truncated to 0xFF)
        if (!decomposed) for (SizeT i = 0; i < contour_colors->N_Elements(); ++i) {
            (*contour_colors)[i] &= 0xFF;
          }

        static int c_linestyleIx = e->KeywordIx("C_LINESTYLE");
        bool dostyle = false;
        static int c_thickIx = e->KeywordIx("C_THICK");
        bool dothick = false;

        if (e->GetKW(c_thickIx) != NULL) {
          thick = e->GetKWAs<DFloatGDL>(c_thickIx);
          dothick = true;
        } else {
          // Get THICK from PLOT system variable
          thick = new DFloatGDL(1, BaseGDL::NOZERO);
          thick_guard.Init(thick); // delete upon exit
          (*thick) = gdlGetPenThickness(e, actStream);
          dothick = false;
        }
        if (e->GetKW(C_LABELS) != NULL) {
          labels = e->GetKWAs<DLongGDL>(C_LABELS);
          dolabels = true;
        } else { //every other level
          labels = new DLongGDL(dimension(nlevel), BaseGDL::ZERO);
          labels_guard.Init(labels);
          (*labels)[0]=1;
          for (SizeT i = 1; i < nlevel; ++i) (*labels)[i] = (i - 1) % 2; //by default every other contour is labeled
          if (label) dolabels = true; //yes!
        }
        if (e->GetKW(c_linestyleIx) != NULL) {
          style = e->GetKWAs<DLongGDL>(c_linestyleIx);
          dostyle = true;
        }

        if (e->GetKW(C_ORIENTATION) != NULL) {
          orientation = e->GetKWAs<DFloatGDL>(C_ORIENTATION);
          doori = true;
        } else {
          orientation = new DFloatGDL(dimension(1), BaseGDL::ZERO);
          orientation_guard.Init(orientation);
          (*orientation)[0] = 0;
        }
        
        if (e->GetKW(C_SPACING) != NULL) {
          spacing = e->GetKWAs<DFloatGDL>(C_SPACING);
          if ((*spacing)[0] > 0) dospacing = true; else if (doori) doori=false; // zero spacing means uniform fill
        } else {
          spacing = new DFloatGDL(dimension(1), BaseGDL::ZERO);
          spacing_guard.Init(spacing);
          (*spacing)[0] = 0.25;
        }
        
        bool hachures = (dospacing || doori);

        //provides some defaults:
        gdlSetPlotCharsize(e, actStream);
        actStream->psty(0); //solid fill by default!

        PLFLT value; //used for all filled contours: they use colortable 1; value is between 0 and 1.
        if (doContourColors) actStream->SetColorMap1Table(nlevel, contour_colors, decomposed); //load colormap1 with given colors (decomposed or not))
        else if (nlevel > 1) actStream->SetColorMap1DefaultColors(nlevel, decomposed); // if 1 contour, it is in foreground color.

        if (fill) { //may be cell_fill
          if (hachures) {
            // apparently, if /NOERASE ( i.e. the intention is to draw hatching above something ) then:
            // if FILL hatching will crisscross (as no underlying background fill is done)
            // but with CELL_FILL (which is what our hatching does always) it will make a nice hatching.
            // without NOERASE, IDL fills the contour with background color before hatching, and CELL_FILL needs not to be used.
            // so without /NOERASE we fill the contour (with fillContour) with background and hatch with CellFillContour
            PLINT ori;
            PLINT spa;

            // C_ORIENTATION = vector of angles of lines to  FILL (needs FILL KW) .
            // C_SPACING= vector of spacing in CENTIMETRES of lines to  FILL (needs FILL KW) .
            // if C_SPACING and C_ORIENTATION absent, FILL will do a solid fill .
            for (SizeT i = 0; i < nlevel; ++i) {
              if (doT3d) gdlStartT3DMatrixDriverTransform(actStream, (clevel[i] - cmin) / (cmax - cmin));
              ori = floor(1e1 * (*orientation)[i % orientation->N_Elements()]); // in tenth of degrees
              spa = floor(1e4 * (*spacing)[i % spacing->N_Elements()]); //in micrometers
              if (dothick) actStream->Thick((*thick)[i % thick->N_Elements()]);
              if (dostyle) gdlLineStyle(actStream, (*style)[i % style->N_Elements()]); //not working; plplot bug see https://sourceforge.net/p/plplot/bugs/111
              //the background if not noerase
              if (!noerase) {
                actStream->psty(0);
                gdlSetGraphicsForegroundColorFromBackgroundKw(e,actStream); //patterns written on background, not transparents!
                contouring.PlotContour(i, CellFillContour);
              }
              //the pattern, now
              actStream->psty(1);
              actStream->pat(1, &ori, &spa);
              if (doContourColors) actStream->Color((*contour_colors)[i % contour_colors->N_Elements()], decomposed); 
              else gdlSetGraphicsForegroundColorFromKw ( e, actStream );
              //we do not use fillContour even if CELL_FILL was not asked for. 
              contouring.PlotContour(i, CellFillContour);
              actStream->psty(0);
            }
          }//end FILL with equispaced lines
          else if (doT3d) { //contours will be filled with solid color and displaced in Z according to their value
            for (SizeT i = 0; i < nlevel; ++i) {
              gdlStartT3DMatrixDriverTransform(actStream, (clevel[i] - cmin) / (cmax - cmin));
              value = static_cast<PLFLT> (i) / nlevel;
              actStream->col1(value);
              contouring.PlotContour(i, CellFillContour);
            }
          } else { 
              for (SizeT i = 0; i < nlevel; ++i) {
                value = static_cast<PLFLT> (i) / nlevel;
                actStream->col1(value);
              contouring.PlotContour(i, CellFillContour);
              }
            }
        } else { //no fill = contours . use normal pen procedures.
          if (!doContourColors) gdlSetGraphicsForegroundColorFromKw(e, actStream);
          DFloat referencePenThickness;
          if (!dothick) {
            gdlSetPenThickness(e, actStream);
            referencePenThickness = gdlGetPenThickness(e, actStream);
          }
          gdlSetPlotCharsize(e, actStream);
          for (SizeT i = 0; i < nlevel; ++i) {
            if (doT3d) gdlStartT3DMatrixDriverTransform(actStream, (clevel[i] - cmin) / (cmax - cmin));
            if (doContourColors) actStream->Color((*contour_colors)[i % contour_colors->N_Elements()], decomposed);
            if (dothick) {
              actStream->Thick((*thick)[i % thick->N_Elements()]);
              referencePenThickness = (*thick)[i % thick->N_Elements()];
            }
            if (dostyle) gdlLineStyle(actStream, (*style)[i % style->N_Elements()]);
            if (dolabels && i < labels->N_Elements()) {
              if (label_thick < referencePenThickness) { 
//                actStream->setcontlabelparam(LABELOFFSET, (PLFLT) label_size, LABELSPACING, 0);
                contouring.PlotContour(i, drawContour);    
                actStream->Thick(label_thick);
              }
//              actStream->setcontlabelparam(LABELOFFSET, (PLFLT) label_size, LABELSPACING * sqrt(label_size), (PLINT) (*labels)[i]);
              contouring.PlotContour(i, drawContour);    
              if (!dothick) gdlSetPenThickness(e, actStream);
            } else {
//              actStream->setcontlabelparam(0,0,0,0);
              contouring.PlotContour(i, drawContour);    
            }
          }
        }
        free(contourable);
      }

    //restore color for boxes
      gdlSetGraphicsForegroundColorFromKw(e, actStream); //COLOR
      //reset driver to 2D plotting routines in all cases
      gdlStop3DDriverTransform(actStream);
    }

private:

    virtual void post_call(EnvT* e, GDLGStream * actStream) {
//      if (recordPath) actStream->stransform(NULL, NULL);
//      actStream->setcontlabelparam(0,0,0,0);
      //plot axes AFTER
        // viewport and world coordinates
        // set the PLOT charsize before setting viewport (margin depend on charsize)
        gdlSetPlotCharsize(e, actStream);
        zValue = gdlSetViewPortAndWorldCoordinates(e, actStream, xStart, xEnd, xLog, yStart, yEnd, yLog, zStart, zEnd, zLog, zValue, iso);

        if (doT3d||flat3d) gdlStartT3DMatrixDriverTransform(actStream, zValue); //call for driver to perform special transform for all further drawing

        //current pen color...
        gdlSetGraphicsForegroundColorFromKw(e, actStream);
        gdlBox(e, actStream, xStart, xEnd, xLog, yStart, yEnd, yLog);

        if (doT3d||flat3d) gdlStop3DDriverTransform(actStream);
      
      actStream->lsty(1); //reset linestyle
      actStream->sizeChar(1.0);
   }

  }; // contour_call class

  void contour(EnvT* e) {
    contour_call contour;
    contour.call(e, 1);
  }

} // namespace
