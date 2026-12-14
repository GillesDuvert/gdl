// Copyright (C) 2008  Werner Smekal
//
// This file is part of PLplot.
//
// PLplot is free software; you can redistribute it and/or modify
// it under the terms of the GNU Library General Public License as published
// by the Free Software Foundation; either version 2 of the License, or
// (at your option) any later version.
//
// PLplot is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Library General Public License for more details.
//
// You should have received a copy of the GNU Library General Public License
// along with PLplot; if not, write to the Free Software
// Foundation, Inc., 51 Franklin Street, Fifth Floor, Boston, MA 02110-1301 USA
//


// TODO:
// - text clipping
// - implement AddToClipRegion for text correctly
//

// wxwidgets headers
#include <wx/wx.h>
#include <wx/graphics.h>
#include <cmath>
#include <wx/cmndata.h>
#include <wx/dcps.h>
#include <wx/dcsvg.h>

#include "plDevs.h"

// plplot headers
#include "plplotP.h"

// std and driver headers
#include "wxwidgets.h"
//define LINE2D, POLYLINE2D
#define LINE2D dummy_line
#define POLYLINE2D dummy_polyline
#include "plplot3d.h"

#include <wx/string.h>
#include <string>

// only compile code if wxGraphicsContext available
#if wxUSE_GRAPHICS_CONTEXT

wxPLDevGC::wxPLDevGC( void ) : wxPLDevBase( wxBACKEND_GC )
{
    m_dc       = NULL;
    m_bitmap   = NULL;
    m_context  = NULL;
    underlined = false;
}


wxPLDevGC::~wxPLDevGC()
{

    delete m_context;
}


void wxPLDevGC::DrawLine( short x1a, short y1a, short x2a, short y2a )
{
    wxDouble       x1 = x1a / scalex;
    wxDouble       y1 = height - y1a / scaley;
    wxDouble       x2 = x2a / scalex;
    wxDouble       y2 = height - y2a / scaley;

    wxGraphicsPath path = m_context->CreatePath();
    path.MoveToPoint( x1, y1 );
    path.AddLineToPoint( x2, y2 );
    m_context->StrokePath( path );

    AddtoClipRegion( (int) x1, (int) y1, (int) x2, (int) y2 );
}

void wxPLDevGC::AnyMod( PLINT mode )
{
   m_dc->SetLogicalFunction( (wxRasterOperationMode) mode );
}

//--------------------------------------------------------------------------
//  void wxPLDevGC::DrawPolyline( short *xa, short *ya, PLINT npts )
//
//  Draw a poly line - coordinates are in the xa and ya arrays.
//--------------------------------------------------------------------------
void wxPLDevGC::DrawPolyline( short *xa, short *ya, PLINT npts )
{

    wxGraphicsPath path = m_context->CreatePath();
    path.MoveToPoint( xa[0] / scalex, height - ya[0] / scaley );
    for ( PLINT i = 1; i < npts; i++ )
        path.AddLineToPoint( xa[i] / scalex, height - ya[i] / scaley );
    m_context->StrokePath( path );

    wxDouble x, y, w, h;
    path.GetBox( &x, &y, &w, &h );
    AddtoClipRegion( (int) x, (int) y, (int) ( x + w ), (int) ( y + h ) );
}


void wxPLDevGC::ClearBackground( PLINT bgr, PLINT bgg, PLINT bgb, PLINT x1, PLINT y1, PLINT x2, PLINT y2 )
{
    // Log_Verbose( "%s", __FUNCTION__ );

    wxDouble x1a, y1a, x2a, y2a;

    if ( x1 < 0 )
        x1a = 0;
    else
        x1a = x1 / scalex;
    if ( y1 < 0 )
        y1a = 0;
    else
        y1a = height - y1 / scaley;
    if ( x2 < 0 )
        x2a = width;
    else
        x2a = x2 / scalex;
    if ( y2 < 0 )
        y2a = height;
    else
        y2a = height - y2 / scaley;

    m_context->SetPen( *( wxThePenList->FindOrCreatePen( wxColour( bgr, bgg, bgb ), 1, wxPENSTYLE_SOLID ) ) );
    m_context->SetBrush( wxBrush( wxColour( bgr, bgg, bgb ) ) );
    m_context->DrawRectangle( x1a, y1a, x2a - x1a, y2a - y1a );

    m_context->SetPen( *( wxThePenList->FindOrCreatePen( wxColour( mColorRedStroke, mColorGreenStroke,
                                  mColorBlueStroke, mStrokeOpacity ),
                              1, wxPENSTYLE_SOLID ) ) );
    m_context->SetBrush( wxBrush( wxColour( mColorRedFill, mColorGreenFill, mColorBlueFill, mStrokeOpacity ) ) );

    AddtoClipRegion( (int) x1a, (int) y1a, (int) x2a, (int) y2a );
}

void wxPLDevGC::FillPolygon(PLStream *pls) {
  // Log_Verbose( "%s", __FUNCTION__ );

  bool isRect = false;
  short* x = pls->dev_x;
  short* y = pls->dev_y;

  if (pls->patt) {
     m_context->SetBrush(CreateAngledHatchBrush(pls));
  } else if (pls->patternFill) {
    wxImage* pattern=(wxImage*)(pls->thePatternBase64);
    wxBitmap patternBmp(*pattern);
    wxBrush brush(patternBmp);
    m_context->SetBrush(brush);
  } 

  if (pls->dev_npts == 4) // Check if it's a rectangle. If so, it can be made faster to display
  {
    if (x[0] == x[1] && x[2] == x[3] && y[0] == y[3] && y[1] == y[2])
      isRect = true;
    else if (x[0] == x[3] && x[1] == x[2] && y[0] == y[1] && y[2] == y[3])
      isRect = true;
  }
  if (pls->dev_npts == 5) {
    if (x[0] == x[4] && y[0] == y[4]) {
      if (x[0] == x[1] && x[2] == x[3] && y[0] == y[3] && y[1] == y[2])
        isRect = true;
      else if (x[0] == x[3] && x[1] == x[2] && y[0] == y[1] && y[2] == y[3])
        isRect = true;
    }
  }

  if (isRect) //isRect) {
  {
    double x1, y1, x2, y2, x0, y0, w, h;

    x1 = x[0] / scalex;
    x2 = x[2] / scalex;
    y1 = height - y[0] / scaley;
    y2 = height - y[2] / scaley;

    if (x1 < x2) {
      x0 = x1;
      w = x2 - x1;
    } else {
      x0 = x2;
      w = x1 - x2;
    }
    if (y1 < y2) {
      y0 = y1;
      h = y2 - y1;
    } else {
      y0 = y2;
      h = y1 - y2;
    }
    m_context->DrawRectangle(x0, y0, w, h);
    AddtoClipRegion((int) x0, (int) y0, (int) w, (int) h);
  } else {
    wxGraphicsPath path = m_context->CreatePath();
    path.MoveToPoint(x[0] / scalex, height - y[0] / scaley);
    for (int i = 1; i < pls->dev_npts; i++)
      path.AddLineToPoint(x[i] / scalex, height - y[i] / scaley);
    path.CloseSubpath();

 if (pls->dev_eofill)
      m_context->FillPath(path, wxODDEVEN_RULE);
    else
      m_context->FillPath(path, wxWINDING_RULE);

    wxDouble bx, by, bw, bh;
    path.GetBox(&bx, &by, &bw, &bh);

    AddtoClipRegion((int) bx, (int) by, (int) (bx + bw), (int) (by + bh));
  }
}

//Largely proposed by IA...
wxBrush wxPLDevGC::CreateAngledHatchBrush(PLStream *pls)
{
    PLFLT FACTOR=(1e-4/2.54*pls->xdpi);
    double spacing = MAX( 2, pls->delta[0]*FACTOR);
  	double lineWidth = MAX(1,pls->width);
    wxColour lineColor( mColorRedStroke, mColorGreenStroke, mColorBlueStroke, mStrokeOpacity );
   // Normalize angle to [0, 180)
    double angle = std::fmod(-pls->inclin[0]/10, 180.0); // minus because wx plots are inversed in Y
    if (angle < 0) angle += 180.0;
	int total = 0;
    int N=pls->lineStyleNumberOfElements;
	for (int i = 0; i < N; i++) {
		total += pls->mark[i];
		total += pls->space[i];
	}
	float neededLength = (total == 0) ? 16 : (float) total * FACTOR;
    // Handle purely horizontal or vertical edge cases cleanly
    if (std::abs(angle) < 1e-3 || std::abs(angle - 180.0) < 1e-3) {
        wxBitmap bmp(neededLength, spacing, 32);
//        bmp.UseAlpha();
        wxMemoryDC dc(bmp);
        dc.SetBackground(*wxTRANSPARENT_BRUSH);
        dc.Clear();
        if (auto* gc = wxGraphicsContext::Create(dc)) {
            gc->SetPen(wxPen(lineColor, lineWidth));
            if (N == 0) {
              gc->StrokeLine(0, spacing / 2.0, neededLength, spacing / 2.0);
            } else {
              int start = 0;
              int end = 0;
              for (int i = 0; i < N; i++) {
                end = start + (float) pls->mark[i] * FACTOR;
                gc->StrokeLine(start, spacing / 2.0, end, spacing / 2.0);
                start += (float) (pls->mark[i] + pls->space[i]) * FACTOR;
              }

            }
            delete gc;
        }
        return wxBrush(bmp);
    }
    if (std::abs(angle - 90.0) < 1e-3) {
        wxBitmap bmp(spacing, neededLength, 32);
//        bmp.UseAlpha();
        wxMemoryDC dc(bmp);
        dc.SetBackground(*wxTRANSPARENT_BRUSH);
        dc.Clear();
        if (auto* gc = wxGraphicsContext::Create(dc)) {
            gc->SetPen(wxPen(lineColor, lineWidth));
            if (N == 0) {
              gc->StrokeLine(spacing / 2.0, 0, spacing / 2.0, neededLength);
            } else {
              int start = 0;
              int end = 0;
              for (int i = 0; i < N; i++) {
                end = start + (float) pls->mark[i] * FACTOR;
                gc->StrokeLine(spacing / 2.0, start, spacing / 2.0, end);
                start += (float) (pls->mark[i] + pls->space[i]) * FACTOR;
              }
            }
            delete gc;
        }
        return wxBrush(bmp);
    }

    // Calculate seamless tile dimensions
    double rad = angle * M_PI / 180.0;
    int tileW = std::max(1, static_cast<int>(std::round(spacing / std::abs(std::sin(rad)))));
    int tileH = std::max(1, static_cast<int>(std::round(spacing / std::abs(std::cos(rad)))));
    //GD: use a maximum size for bitmaps, otherwise wx will crash. This mean accepting that small angles around 0 and 90 are not exact/
    tileW=MIN(1024,tileW);
    tileH=MIN(1024,tileH);
    // Adjust spacing slightly so lines align seamlessly across tile boundaries
    double actualSpacing = (tileW * std::abs(std::sin(rad)) + tileH * std::abs(std::cos(rad))) / 2.0;

    wxBitmap bmp(tileW, tileH, 32);
//    bmp.UseAlpha();

    wxMemoryDC memDC(bmp);
    memDC.SetBackground(*wxTRANSPARENT_BRUSH);
    memDC.Clear();

    wxGraphicsContext* gc = wxGraphicsContext::Create(memDC);
    if (gc) {
        gc->SetPen(wxPen(lineColor, lineWidth));

        // Rotate around the center of the tile
        gc->Translate(tileW / 2.0, tileH / 2.0);
        gc->Rotate(rad);

        // Draw enough parallel lines to cover the bounding diagonal of the tile
        double diag = std::hypot(tileW, tileH);
        int count = static_cast<int>(std::ceil(diag / actualSpacing)) + 1;
        if (N == 0) {
          for (int i = -count; i <= count; ++i) {
              double y = i * actualSpacing;
              gc->StrokeLine(-diag, y, diag, y);
          }
        } else {
          for (int j = -count; j <= count; ++j) {
              double y = y * actualSpacing;
              int start = -diag;
              int end = 0;
              do {
                for (int i = 0; i < N; i++) {
                  end = start + (float) pls->mark[i] * FACTOR;
                  if (end > diag) break;
                  gc->StrokeLine(start, y, end, y);
                  start += (float) (pls->mark[i] + pls->space[i]) * FACTOR;
                }
              } while (end < diag) ;
          }
        }
        delete gc;
    }

    memDC.SelectObject(wxNullBitmap);
    return wxBrush(bmp);
}

// paths need to be in ints, not shorts, as shorts may overflow in this case. 
void wxPLDevGC::FillPath(PLStream *pls) {
  // Log_Verbose( "%s", __FUNCTION__ );
  if (pls->patt) {
     m_context->SetBrush(CreateAngledHatchBrush(pls));
  } else if (pls->patternFill) {
    wxImage* pattern=(wxImage*)(pls->thePatternBase64);
    wxBitmap patternBmp(*pattern);
    wxBrush brush(patternBmp);
    m_context->SetBrush(brush);
  } 
  wxGraphicsPath path = m_context->CreatePath();
  for (int i = 0; i < pls->dev_npath; ++i) {
    PLINT* x = pls->dev_pathx[i];
    PLINT* y = pls->dev_pathy[i];
    path.MoveToPoint(x[0] / scalex, height - y[0] / scaley);
    for (int j = 1; j < pls->dev_pathnxy[i]; ++j) {
      switch (x[j]) {
        case -1: //line
          path.AddLineToPoint(x[j+1] / scalex, height - y[j+1] / scaley);
          j++;
          break;
        case -2:
          path.AddQuadCurveToPoint(x[j+1] / scalex, height - y[j+1]/ scaley, x[j+2] / scalex, height - y[j+2] / scaley);
          j+=2;
          break;
        case -3:
          path.AddCurveToPoint(x[j+1] / scalex, height - y[j+1] / scaley, x[j+2] / scalex, height - y[j+2] / scaley, x[j+3] / scalex, height - y[j+3] / scaley);
          j+=3;
          break;
        default:
          printf("should not happen in FillPolygons(%d), please report!\n",x[j]);
      }
    }
    path.CloseSubpath();
  }
  if (pls->dev_eofill)
    m_context->FillPath(path, wxODDEVEN_RULE);
  else
    m_context->FillPath(path, wxWINDING_RULE);
   if (pls->patternFill) pls->patternFill=0;
  wxDouble bx, by, bw, bh;
  path.GetBox(&bx, &by, &bw, &bh);
  AddtoClipRegion((int) bx, (int) by, (int) (bx + bw), (int) (by +bh));
}
void wxPLDevGC::BlitRectangle( wxDC* dc, int vX, int vY, int vW, int vH )
{
    // Log_Verbose( "%s", __FUNCTION__ );

    if ( m_dc )
        dc->Blit( vX, vY, vW, vH, m_dc, vX, vY );
}


void wxPLDevGC::CreateCanvas()
{
    // Log_Verbose( "%s", __FUNCTION__ );

    if ( m_dc )
    {
        delete m_context;
        m_context = wxGraphicsContext::Create( *( (wxMemoryDC *) m_dc ) );
        // see what procedure PROFILES do.
    }
}


void wxPLDevGC::SetWidth( PLStream *pls )
{
    // Log_Verbose( "%s", __FUNCTION__ );

    m_context->SetPen( *( wxThePenList->FindOrCreatePen( wxColour( mColorRedStroke, mColorGreenStroke,
                                  mColorBlueStroke, mStrokeOpacity ),
                              pls->width > 0 ? pls->width : 1, wxPENSTYLE_SOLID ) ) );
}


void wxPLDevGC::SetColor0( PLStream *pls )
{
    // Log_Verbose( "%s", __FUNCTION__ );

    mColorRedStroke   = pls->curcolor.r;
    mColorGreenStroke = pls->curcolor.g;
    mColorBlueStroke  = pls->curcolor.b;
    mColorRedFill     = pls->curcolor.r;
    mColorGreenFill   = pls->curcolor.g;
    mColorBlueFill    = pls->curcolor.b;
    mStrokeOpacity    = (unsigned char) ( pls->curcolor.a * 255 );

    m_context->SetPen( *( wxThePenList->FindOrCreatePen( wxColour( mColorRedStroke, mColorGreenStroke,
                                  mColorBlueStroke, mStrokeOpacity ),
                              pls->width > 0 ? pls->width : 1, wxPENSTYLE_SOLID ) ) );
    m_context->SetBrush( wxBrush( wxColour( mColorRedFill, mColorGreenFill, mColorBlueFill, mStrokeOpacity ) ) );
}


void wxPLDevGC::SetColor1( PLStream *pls )
{
    // Log_Verbose( "%s", __FUNCTION__ );

    mColorRedStroke   = pls->curcolor.r;
    mColorGreenStroke = pls->curcolor.g;
    mColorBlueStroke  = pls->curcolor.b;
    mColorRedFill     = pls->curcolor.r;
    mColorGreenFill   = pls->curcolor.g;
    mColorBlueFill    = pls->curcolor.b;
    mStrokeOpacity    = (unsigned char) ( pls->curcolor.a * 255 );

    m_context->SetPen( *( wxThePenList->FindOrCreatePen( wxColour( mColorRedStroke, mColorGreenStroke,
                                  mColorBlueStroke, mStrokeOpacity ),
                              pls->width > 0 ? pls->width : 1, wxPENSTYLE_SOLID ) ) );
    m_context->SetBrush( wxBrush( wxColour( mColorRedFill, mColorGreenFill, mColorBlueFill, mStrokeOpacity ) ) );
}


//--------------------------------------------------------------------------
//  void wx_set_dc( PLStream* pls, wxDC* dc )
//
//  Adds a dc to the stream. The associated device is attached to the canvas
//  as the property "dev".
//--------------------------------------------------------------------------
void wxPLDevGC::SetExternalBuffer( void* dc )
{
    // Log_Verbose( "%s", __FUNCTION__ );

    m_dc      = (wxDC *) dc; // Add the dc to the device
    m_context = wxGraphicsContext::Create( *( (wxMemoryDC *) m_dc ) );
  
// something possible with wxWidgets 3.3.3: write a SVG   
//  wxSVGFileDC* svg=new wxSVGFileDC("output.svg", 1024, 680, 72);
//  m_dc=(wxDC*) svg; // new  	wxSVGFileDC ("output.svg", 1024, 680, 72);
//  m_context = svg->GetGraphicsContext 	( 		) 	;
 // 
    char* do_antialias = getenv("GDL_NO_ANTIALIASING");
    if (do_antialias != NULL) m_context->SetAntialiasMode(wxANTIALIAS_NONE); //GD May 2022 force no antialias as antialiasing prevents erasing lines by redrawing them ontop by a color 0.
	//NOTE: antialiasing and no double buffer makes plots very slow.
    ready     = true;
//    ownGUI    = false;
}



#endif
