//      Polygon pattern fill.
//
// Copyright (C) 2004-2015 Alan W. Irwin
// Copyright (C) 2005, 2006, 2007, 2008, 2009  Arjen Markus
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
//

#include "plplotP.h"

unsigned char* pathFillMask(PLStream *pls, PLINT M, PLINT N, PLINT *pm, PLINT *pn, PLINT *xoff, PLINT *yoff) {
	// compute scaling
	float phyxmax=pls->phyxma;
	float phyymax=pls->phyyma;
	float scalex=(float)(M)/phyxmax;
	float scaley=(float)(N)/phyymax;
	int len = 0;
	for (int i = 0; i < pls->dev_npath; ++i) len += pls->dev_pathnxy[i]; // 
	//Need some preparation: put all pathx in a row, mark the subpath lengths 
	int *subpath_lengths = (int *) malloc(sizeof (*subpath_lengths) * pls->dev_npath);
	short *xa = (short*) malloc(sizeof (short) * len);
	short *ya = (short*) malloc(sizeof (short) * len);
	xa[0] = pls->dev_pathx[0][0];
	PLINT xmin = xa[0];
	PLINT xmax = xmin;
	ya[0] = pls->dev_pathy[0][0];
	PLINT ymin = ya[0];
	PLINT ymax = ymin;
	int k = 0;
	for (int i = 0; i < pls->dev_npath; ++i) {
		PLINT* x = pls->dev_pathx[i];
		PLINT* y = pls->dev_pathy[i];
		int l = 0;
		for (int j = 0; j < pls->dev_pathnxy[i]; ++j) {
			if (x[j] >= 0) {
				short sx = x[j];
				short sy = y[j];
				xa[k] = sx;
				ya[k] = sy;
				xmin = MIN(xmin, sx);
				xmax = MAX(xmax, sx);
				ymin = MIN(ymin, sy);
				ymax = MAX(ymax, sy);
				k++;
				l++;
			}
		}
		subpath_lengths[i] = l;
	}
	xmax*=scalex;
	xmin*=scalex;
	ymax*=scaley;
	ymin*=scaley;
	PLINT m = xmax - xmin + 1;
	PLINT n = ymax - ymin + 1;
	if (n <= 2 || m <= 2) return NULL;
	unsigned char *pixels = (char*) malloc(m * n);
	memset(pixels, 0, m * n);
/*
	printf("vignette %d x %d @ %d,%d\n", m, n, xmin, ymin);
*/
	plSTBTTFill_short(xa, ya, len, pls->dev_npath, subpath_lengths, pixels, m, n, scalex, scaley, xmin, ymin, pls->dev_eofill); //0: use zero-winding, 1:use EOFILL
	free(subpath_lengths);
	free(xa);
	free(ya);
	*xoff = xmin;
	*yoff = ymin;
	*pm = m;
	*pn = n;
	return pixels;
}



#define INSIDE( ix, iy )    ( BETW( ix, xmin, xmax ) && BETW( iy, ymin, ymax ) )

#define DTOR       ( PI / 180. )
#define BINC       50
// Near-border comparison criterion (NBCC).
#define PL_NBCC    2
// Variant of BETW that returns true if between or within PL_NBCC of it.
#define BETW_NBCC( ix, ia, ib )    ( ( ( ix ) <= ( ia + PL_NBCC ) && ( ix ) >= ( ib - PL_NBCC ) ) || ( ( ix ) >= ( ia - PL_NBCC ) && ( ix ) <= ( ib + PL_NBCC ) ) )

// Status codes ORed together in the return from notcrossed.
// PL_NOT_CROSSED is set whenever the two line segments definitely
// (i.e., intersection not near the ends or completely apart)
// do not cross each other.
//
// PL_NEAR_A1 is set if the intersect is near (+/- PL_NBCC) the first
// end of line segment A.
//
// PL_NEAR_A2 is set if the intersect is near (+/- PL_NBCC) the second
// end of line segment A.
//
// PL_NEAR_B1 is set if the intersect is near (+/- PL_NBCC) the first
// end of line segment B.
//
// PL_NEAR_B2 is set if the intersect is near (+/- PL_NBCC) the second
// end of line segment B.
//
// PL_NEAR_PARALLEL is set if the two line segments are nearly parallel
// with each other, i.e., a change in one of the coordinates of up to
// (+/- PL_NBCC) would render them exactly parallel.
//
// PL_PARALLEL is set if the two line segments are exactly parallel
// with each other.
//
enum PL_CrossedStatus
{
    PL_NOT_CROSSED   = 0x1,
    PL_NEAR_A1       = 0x2,
    PL_NEAR_A2       = 0x4,
    PL_NEAR_B1       = 0x8,
    PL_NEAR_B2       = 0x10,
    PL_NEAR_PARALLEL = 0x20,
    PL_PARALLEL      = 0x40
};

struct point
{
    PLINT x, y;
};
static PLINT bufferleng, buffersize, *buffer;

// Static function prototypes

static int
compar( const void *, const void * );

static void
addcoord( PLINT, PLINT );

static void
tran( PLINT *, PLINT *, PLFLT, PLFLT );

static void
buildlist( PLINT, PLINT, PLINT, PLINT, PLINT, PLINT, PLINT );

static int
notpointinpolygon( PLINT n, PLINT_VECTOR x, PLINT_VECTOR y, PLINT xp, PLINT yp );

static int
circulation( PLINT *x, PLINT *y, PLINT npts );

static int
notcrossed( PLINT *xintersect, PLINT *yintersect,
            PLINT xA1, PLINT yA1, PLINT xA2, PLINT yA2,
            PLINT xB1, PLINT yB1, PLINT xB2, PLINT yB2 );

void c_plfill_one( PLINT n, PLFLT_VECTOR x, PLFLT_VECTOR y, void (func)( short *, short *, PLINT ) )
{
    PLINT _xpoly[PL_MAXPOLY], _ypoly[PL_MAXPOLY];
    PLINT *xpoly, *ypoly;
    PLINT i, npts;
    PLFLT xt, yt;

    if ( plsc->level < 3 )
    {
        plabort( "plfill: Please set up window first" );
        return;
    }
    if ( n < 3 )
    {
        plabort( "plfill: Not enough points in object" );
        return;
    }
    npts = n;
    if ( n > PL_MAXPOLY - 1 )
    {
        xpoly = (PLINT *) malloc( (size_t) ( n + 1 ) * sizeof ( PLINT ) );
        ypoly = (PLINT *) malloc( (size_t) ( n + 1 ) * sizeof ( PLINT ) );

        if ( ( xpoly == NULL ) || ( ypoly == NULL ) )
        {
            plexit( "plfill: Insufficient memory for large polygon" );
        }
    }
    else
    {
        xpoly = _xpoly;
        ypoly = _ypoly;
    }

    for ( i = 0; i < n; i++ )
    {
        TRANSFORM( x[i], y[i], &xt, &yt );
        xpoly[i] = plP_wcpcx( xt );
        ypoly[i] = plP_wcpcy( yt );
    }

    if ( xpoly[0] != xpoly[n - 1] || ypoly[0] != ypoly[n - 1] )
    {
        n++;
        xpoly[n - 1] = xpoly[0];
        ypoly[n - 1] = ypoly[0];
    }

    plP_plfclp( xpoly, ypoly, n, plsc->clpxmi, plsc->clpxma,
        plsc->clpymi, plsc->clpyma, func);

    if ( npts > PL_MAXPOLY - 1 )
    {
        free( xpoly );
        free( ypoly );
    }
}

//--------------------------------------------------------------------------
// void plfill()
//
// Pattern fills the polygon bounded by the input points.
// For a number of vertices greater than PL_MAXPOLY-1, memory is managed via
// malloc/free. Otherwise statically defined arrays of length PL_MAXPOLY
// are used.
// The final point is explicitly added if it doesn't match up to the first,
// to prevent clipping problems.
//--------------------------------------------------------------------------

void
c_plfill(PLINT n, PLFLT_VECTOR x, PLFLT_VECTOR y) {
	PLINT nelem[1];
	nelem[0]=n;
	c_plfill_multi(1, &x, &y, nelem);
}
void
c_plfill_multi(PLINT npoly, PLFLT_VECTOR *x, PLFLT_VECTOR *y, PLINT_VECTOR nelem) {
	PLFLT xt, yt;
	if (plsc->level < 3) {
		plabort("plfill: Please set up window first");
		return;
	}

	if (plsc->patt > 0 && ! plsc->doPatternedFills) {
		printf("c_plfill_multi() : device should manage patterned fills now, please report!");
		for (int i = 0; i < npoly; ++i) {
			c_plfill_one(nelem[i], x[i], y[i], plP_fill);
		}
	} else { //unleash full EOFILL power
		// make 'path-compatible' list of coordinates
		PLINT** xpoly = (PLINT**) malloc(npoly * sizeof (PLINT*));
		PLINT** ypoly = (PLINT**) malloc(npoly * sizeof (PLINT*));
		PLINT* pathsize = (PLINT*) malloc(npoly * sizeof (PLINT));
		for (int ipoly = 0; ipoly < npoly; ++ipoly) {
			PLINT npts=nelem[ipoly];
			// transform & clip each polygon. Needs another intermediary x and y, integers as x and y are const.
			PLINT *xint=(PLINT*) malloc(npts * sizeof (PLINT));
			PLINT *yint=(PLINT*) malloc(npts * sizeof (PLINT));
			PLINT *xclp=(PLINT*) malloc((2*npts+2) * sizeof (PLINT));
			PLINT *yclp=(PLINT*) malloc((2*npts+2) * sizeof (PLINT));
			PLINT ncpts;
			for (int i = 0; i < nelem[ipoly]; i++ )
			{
				TRANSFORM(x[ipoly][i], y[ipoly][i], &xt, &yt);
				xint[i] = plP_wcpcx( xt );
				yint[i] = plP_wcpcy( yt );
			}
			//need to clip 1 pixel less than plsc->clp*** box otherwise problems with some drivers (x11, mem)
			plP_clippolygon( xint, yint, nelem[ipoly],plsc->clpxmi+1, plsc->clpxma-1, plsc->clpymi+1, plsc->clpyma-1, xclp, yclp, &ncpts);
			if (ncpts == 0 ) {pathsize[ipoly]=0;goto next;}
			pathsize[ipoly]=2 * (ncpts+1) -1; //[val, nelem[ipoly)-1 x [-1, val] + [-1, val] for closing the path.
			xpoly[ipoly]=(PLINT*) malloc(pathsize[ipoly] * sizeof (PLINT));
			ypoly[ipoly]=(PLINT*) malloc(pathsize[ipoly] * sizeof (PLINT));
			xpoly[ipoly][0] = xclp[0];
			ypoly[ipoly][0] = yclp[0];
			int k=1;
			for (int i = 1; i< ncpts; ++i) {
				xpoly[ipoly][k]=-1; //code
				k++;
				xpoly[ipoly][k] = xclp[i];
				ypoly[ipoly][k] = yclp[i];
				k++;
			}
			//close path
			xpoly[ipoly][k]=-1; //code
			k++;
			xpoly[ipoly][k] = xpoly[ipoly][0];
			ypoly[ipoly][k] = ypoly[ipoly][0];
			k++;
			// free clipped intermediaries
next:		free(xint);
			free(yint);
			free(xclp);
			free(yclp);
		}
		plP_pathfill(xpoly, ypoly, pathsize, npoly, 1); //use dev_eofill

		for (int ipoly = 0; ipoly < npoly; ++ipoly) {
			free(xpoly[ipoly]);
			free(ypoly[ipoly]);
		}
		free(ypoly);
		free(xpoly);
		free(pathsize);
	}

}


//--------------------------------------------------------------------------
// void plfill_soft()
//
// Pattern fills in software the polygon bounded by the input points.
//--------------------------------------------------------------------------

void
plfill_soft( short *x, short *y, PLINT n )
{
    PLINT  i, j;
    PLINT  xp1, yp1, xp2, yp2, xp3, yp3;
    PLINT  k, dinc;
    PLFLT  ci, si;
    PLINT  plbuf_write;
    double temp;

    buffersize = 2 * BINC;
    buffer     = (PLINT *) malloc( (size_t) buffersize * sizeof ( PLINT ) );
    if ( !buffer )
    {
        plabort( "plfill: Out of memory" );
        return;
    }

    //do not write the hatching lines to the buffer as we have already
    //written the fill to the buffer

// Loop over sets of lines in pattern

    for ( k = 0; k < plsc->nps; k++ )
    {
        bufferleng = 0;

        temp = DTOR * plsc->inclin[k] * 0.1;
        si   = sin( temp ) * plsc->ypmm;
        ci   = cos( temp ) * plsc->xpmm;

        // normalize: 1 = si*si + ci*ci

        temp = sqrt( (double) ( si * si + ci * ci ) );
        si  /= temp;
        ci  /= temp;

        dinc = (PLINT) ( plsc->delta[k] * SSQR( plsc->ypmm * ABS( ci ),
                             plsc->xpmm * ABS( si ) ) / 1000. );

        if ( dinc < 0 )
            dinc = -dinc;
        if ( dinc == 0 )
            dinc = 1;

        xp1 = x[n - 2];
        yp1 = y[n - 2];
        tran( &xp1, &yp1, (PLFLT) ci, (PLFLT) si );

        xp2 = x[n - 1];
        yp2 = y[n - 1];
        tran( &xp2, &yp2, (PLFLT) ci, (PLFLT) si );

// Loop over points in polygon

        for ( i = 0; i < n; i++ )
        {
            xp3 = x[i];
            yp3 = y[i];
            tran( &xp3, &yp3, (PLFLT) ci, (PLFLT) si );
            buildlist( xp1, yp1, xp2, yp2, xp3, yp3, dinc );
            xp1 = xp2;
            yp1 = yp2;
            xp2 = xp3;
            yp2 = yp3;
        }

// Sort list by y then x

        qsort( (void *) buffer, (size_t) bufferleng / 2,
            (size_t) sizeof ( struct point ), compar );

// OK, now do the hatching

        i = 0;

        while ( i < bufferleng )
        {
            xp1 = buffer[i];
            yp1 = buffer[i + 1];
            i  += 2;
            xp2 = xp1;
            yp2 = yp1;
            tran( &xp1, &yp1, (PLFLT) ci, (PLFLT) ( -si ) );
            plP_movphy( xp1, yp1 );
            xp1 = buffer[i];
            yp1 = buffer[i + 1];
            i  += 2;
            if ( yp2 != yp1 )
            {
                fprintf( stderr, "plfill: oh oh we are lost\n" );
                for ( j = 0; j < bufferleng; j += 2 )
                {
                    fprintf( stderr, "plfill: %d %d\n",
                        (int) buffer[j], (int) buffer[j + 1] );
                }
                continue;       // Uh oh we're lost
            }
            tran( &xp1, &yp1, (PLFLT) ci, (PLFLT) ( -si ) );
            plP_draphy( xp1, yp1 );
        }
    }
    //reinstate the buffer writing parameter and free memory
    free( (void *) buffer );
}

//--------------------------------------------------------------------------
// Utility functions
//--------------------------------------------------------------------------

void
tran( PLINT *a, PLINT *b, PLFLT c, PLFLT d )
{
    PLINT ta, tb;

    ta = *a;
    tb = *b;

    *a = (PLINT) floor( (double) ( ta * c + tb * d + 0.5 ) );
    *b = (PLINT) floor( (double) ( tb * c - ta * d + 0.5 ) );
}

void
buildlist( PLINT xp1, PLINT yp1, PLINT xp2, PLINT yp2, PLINT PL_UNUSED( xp3 ), PLINT yp3,
           PLINT dinc )
{
    PLINT min_y, max_y;
    PLINT dx, dy, cstep, nstep, ploty, plotx;

    dx = xp2 - xp1;
    dy = yp2 - yp1;

    if ( dy == 0 )
    {
        if ( yp2 > yp3 && ( ( yp2 % dinc ) == 0 ) )
            addcoord( xp2, yp2 );
        return;
    }

    if ( dy > 0 )
    {
        cstep = 1;
        min_y = yp1;
        max_y = yp2;
    }
    else
    {
        cstep = -1;
        min_y = yp2;
        max_y = yp1;
    }

    nstep = ( yp3 > yp2 ? 1 : -1 );
    if ( yp3 == yp2 )
        nstep = 0;

    // Build coordinate list

    ploty = ( min_y / dinc ) * dinc;
    if ( ploty < min_y )
        ploty += dinc;

    for (; ploty <= max_y; ploty += dinc )
    {
        if ( ploty == yp1 )
            continue;
        if ( ploty == yp2 )
        {
            if ( cstep == -nstep )
                continue;
            if ( yp2 == yp3 && yp1 > yp2 )
                continue;
        }
        plotx = xp1 + (PLINT) floor( ( (double) ( ploty - yp1 ) * dx ) / dy + 0.5 );
        addcoord( plotx, ploty );
    }
}

void
addcoord( PLINT xp1, PLINT yp1 )
{
    PLINT *temp;

    if ( bufferleng + 2 > buffersize )
    {
        buffersize += 2 * BINC;
        temp        = (PLINT *) realloc( (void *) buffer,
            (size_t) buffersize * sizeof ( PLINT ) );
        if ( !temp )
        {
            free( (void *) buffer );
            plexit( "plfill: Out of memory!" );
        }
        buffer = temp;
    }

    buffer[bufferleng++] = xp1;
    buffer[bufferleng++] = yp1;
}

int
compar( const void *pnum1, const void *pnum2 )
{
    const struct point *pnt1, *pnt2;

    pnt1 = (const struct point *) pnum1;
    pnt2 = (const struct point *) pnum2;

    if ( pnt1->y < pnt2->y )
        return -1;
    else if ( pnt1->y > pnt2->y )
        return 1;

    // Only reach here if y coords are equal, so sort by x

    if ( pnt1->x < pnt2->x )
        return -1;
    else if ( pnt1->x > pnt2->x )
        return 1;

    return 0;
}
//--------------------------------------------------------------------------
// void plP_plfclp()
//
// Fills a polygon within the clip limits.
//--------------------------------------------------------------------------

void
plP_clippolygon( PLINT *x, PLINT *y, PLINT npts,
            PLINT xmin, PLINT xmax, PLINT ymin, PLINT ymax,
            PLINT *xclp, PLINT *yclp, PLINT* ncpts)
{
	*ncpts=0;
    PLINT i, x1, x2, y1, y2;
    int   iclp = 0, iout = 2;
    int   drawable;
    int   crossed_xmin1 = 0, crossed_xmax1 = 0;
    int   crossed_ymin1 = 0, crossed_ymax1 = 0;
    int   crossed_xmin2 = 0, crossed_xmax2 = 0;
    int   crossed_ymin2 = 0, crossed_ymax2 = 0;
    int   crossed_up    = 0, crossed_down = 0;
    int   crossed_left  = 0, crossed_right = 0;
    int   inside_lb;
    int   inside_lu;
    int   inside_rb;
    int   inside_ru;

    // Must have at least 3 points and draw() specified
    if ( npts < 3 )
        return;

    inside_lb = !notpointinpolygon( npts, x, y, xmin, ymin );
    inside_lu = !notpointinpolygon( npts, x, y, xmin, ymax );
    inside_rb = !notpointinpolygon( npts, x, y, xmax, ymin );
    inside_ru = !notpointinpolygon( npts, x, y, xmax, ymax );

    for ( i = 0; i < npts - 1; i++ )
    {
        x1 = x[i]; x2 = x[i + 1];
        y1 = y[i]; y2 = y[i + 1];

        drawable = ( INSIDE( x1, y1 ) && INSIDE( x2, y2 ) );
        if ( !drawable )
            drawable = !plP_clipline( &x1, &y1, &x2, &y2,
                xmin, xmax, ymin, ymax );

        if ( drawable )
        {
            // Boundary crossing condition -- coming in.
            crossed_xmin2 = ( x1 == xmin ); crossed_xmax2 = ( x1 == xmax );
            crossed_ymin2 = ( y1 == ymin ); crossed_ymax2 = ( y1 == ymax );

            crossed_left  = ( crossed_left || crossed_xmin2 );
            crossed_right = ( crossed_right || crossed_xmax2 );
            crossed_down  = ( crossed_down || crossed_ymin2 );
            crossed_up    = ( crossed_up || crossed_ymax2 );
            iout          = iclp + 2;
            // If the first segment, just add it.

            if ( iclp == 0 )
            {
                xclp[iclp] =  x1; yclp[iclp] =  y1; iclp++;
                xclp[iclp] =  x2; yclp[iclp] =  y2; iclp++;
            }

            // Not first point.  If first point of this segment matches up to the
            // previous point, just add it.

            else if ( x1 == (int) xclp[iclp - 1] && y1 == (int) yclp[iclp - 1] )
            {
                xclp[iclp] =  x2; yclp[iclp] =  y2; iclp++;
            }

            // Otherwise, we need to add both points, to connect the points in the
            // polygon along the clip boundary.  If we encircled a corner, we have
            // to add that first.
            //

            else
            {
                // Treat the case where we encircled two corners:
                // Construct a polygon out of the subset of vertices
                // Note that the direction is important too when adding
                // the extra points
                xclp[iclp + 1] =  x2; yclp[iclp + 1] =  y2;
                xclp[iclp + 2] =  x1; yclp[iclp + 2] =  y1;
                iout           = iout - iclp + 1;
                // Upper two
                if ( ( ( crossed_xmin1 && crossed_xmax2 ) ||
                       ( crossed_xmin2 && crossed_xmax1 ) ) &&
                     inside_lu )
                {
                    if ( crossed_xmin1 )
                    {
                        xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
                        xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
                    }
                    else
                    {
                        xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
                        xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
                    }
                }
                // Lower two
                else if ( ( ( crossed_xmin1 && crossed_xmax2 ) ||
                            ( crossed_xmin2 && crossed_xmax1 ) ) &&
                          inside_lb )
                {
                    if ( crossed_xmin1 )
                    {
                        xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
                        xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
                    }
                    else
                    {
                        xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
                        xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
                    }
                }
                // Left two
                else if ( ( ( crossed_ymin1 && crossed_ymax2 ) ||
                            ( crossed_ymin2 && crossed_ymax1 ) ) &&
                          inside_lb )
                {
                    if ( crossed_ymin1 )
                    {
                        xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
                        xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
                    }
                    else
                    {
                        xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
                        xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
                    }
                }
                // Right two
                else if ( ( ( crossed_ymin1 && crossed_ymax2 ) ||
                            ( crossed_ymin2 && crossed_ymax1 ) ) &&
                          inside_rb )
                {
                    if ( crossed_ymin1 )
                    {
                        xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
                        xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
                    }
                    else
                    {
                        xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
                        xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
                    }
                }
                // Now the case where we encircled one corner
                // Lower left
                else if ( ( crossed_xmin1 && crossed_ymin2 ) ||
                          ( crossed_ymin1 && crossed_xmin2 ) )
                {
                    xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
                }
                // Lower right
                else if ( ( crossed_xmax1 && crossed_ymin2 ) ||
                          ( crossed_ymin1 && crossed_xmax2 ) )
                {
                    xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
                }
                // Upper left
                else if ( ( crossed_xmin1 && crossed_ymax2 ) ||
                          ( crossed_ymax1 && crossed_xmin2 ) )
                {
                    xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
                }
                // Upper right
                else if ( ( crossed_xmax1 && crossed_ymax2 ) ||
                          ( crossed_ymax1 && crossed_xmax2 ) )
                {
                    xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
                }

                // Now add current segment.
                xclp[iclp] =  x1; yclp[iclp] =  y1; iclp++;
                xclp[iclp] =  x2; yclp[iclp] =  y2; iclp++;
            }

            // Boundary crossing condition -- going out.
            crossed_xmin1 = ( x2 == xmin ); crossed_xmax1 = ( x2 == xmax );
            crossed_ymin1 = ( y2 == ymin ); crossed_ymax1 = ( y2 == ymax );
        }
    }

    // Limit case - all vertices are outside of bounding box.  So just fill entire
    // box, *if* the bounding box is completely encircled.
    //
    if ( iclp == 0 )
    {
        if ( inside_lb )
        {
            xclp[0] =  xmin; yclp[0] =  ymin;
            xclp[1] =  xmax; yclp[1] =  ymin;
            xclp[2] =  xmax; yclp[2] =  ymax;
            xclp[3] =  xmin; yclp[3] =  ymax;
            xclp[4] =  xmin; yclp[4] =  ymin;
			*ncpts=5;
			return;
        }
    }

    // Now handle cases where fill polygon intersects two sides of the box

    if ( iclp >= 2 )
    {
        int debug = 0;
        int dir   = circulation( x, y, npts );
        if ( debug )
        {
            if ( ( xclp[0] ==  xmin && xclp[iclp - 1] ==  xmax ) ||
                 ( xclp[0] ==  xmax && xclp[iclp - 1] ==  xmin ) ||
                 ( yclp[0] ==  ymin && yclp[iclp - 1] ==  ymax ) ||
                 ( yclp[0] ==  ymax && yclp[iclp - 1] ==  ymin ) ||
                 ( xclp[0] ==  xmin && yclp[iclp - 1] ==  ymin ) ||
                 ( yclp[0] ==  ymin && xclp[iclp - 1] ==  xmin ) ||
                 ( xclp[0] ==  xmax && yclp[iclp - 1] ==  ymin ) ||
                 ( yclp[0] ==  ymin && xclp[iclp - 1] ==  xmax ) ||
                 ( xclp[0] ==  xmax && yclp[iclp - 1] ==  ymax ) ||
                 ( yclp[0] ==  ymax && xclp[iclp - 1] ==  xmax ) ||
                 ( xclp[0] ==  xmin && yclp[iclp - 1] ==  ymax ) ||
                 ( yclp[0] ==  ymax && xclp[iclp - 1] ==  xmin ) )
            {
                printf( "dir=%d, clipped points:\n", dir );
                for ( i = 0; i < iclp; i++ )
                    printf( " x[%d]=%hd y[%d]=%hd", i, xclp[i], i, yclp[i] );
                printf( "\n" );
                printf( "pre-clipped points:\n" );
                for ( i = 0; i < npts; i++ )
                    printf( " x[%d]=%d y[%d]=%d", i, x[i], i, y[i] );
                printf( "\n" );
            }
        }

        // The cases where the fill region is divided 2/2
        // Divided horizontally
        if ( xclp[0] ==  xmin && xclp[iclp - 1] ==  xmax )
        {
            if ( dir > 0 )
            {
                xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
                xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
            }
            else
            {
                xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
                xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
            }
        }
        else if ( xclp[0] ==  xmax && xclp[iclp - 1] ==  xmin )
        {
            if ( dir > 0 )
            {
                xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
                xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
            }
            else
            {
                xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
                xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
            }
        }

        // Divided vertically
        else if ( yclp[0] ==  ymin && yclp[iclp - 1] ==  ymax )
        {
            if ( dir > 0 )
            {
                xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
                xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
            }
            else
            {
                xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
                xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
            }
        }
        else if ( yclp[0] ==  ymax && yclp[iclp - 1] ==  ymin )
        {
            if ( dir > 0 )
            {
                xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
                xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
            }
            else
            {
                xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
                xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
            }
        }

        // The cases where the fill region is divided 3/1 --
        //    LL           LR           UR           UL
        // +-----+      +-----+      +-----+      +-----+
        // |     |      |     |      |    \|      |/    |
        // |     |      |     |      |     |      |     |
        // |\    |      |    /|      |     |      |     |
        // +-----+      +-----+      +-----+      +-----+
        //
        // Note when we go the long way around, if the direction is reversed the
        // three vertices must be visited in the opposite order.
        //
        // LL, short way around
        else if ( ( xclp[0] ==  xmin && yclp[iclp - 1] ==  ymin && dir < 0 ) ||
                  ( yclp[0] ==  ymin && xclp[iclp - 1] ==  xmin && dir > 0 ) )
        {
            xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
        }
        // LL, long way around, counterclockwise
        else if ( ( xclp[0] ==  xmin && yclp[iclp - 1] ==  ymin && dir > 0 ) )
        {
            xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
            xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
            xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
        }
        // LL, long way around, clockwise
        else if ( ( yclp[0] == ymin && xclp[iclp - 1] == xmin && dir < 0 ) )
        {
            xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
            xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
            xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
        }
        // LR, PLINT way around
        else if ( ( xclp[0] ==  xmax && yclp[iclp - 1] ==  ymin && dir > 0 ) ||
                  ( yclp[0] ==  ymin && xclp[iclp - 1] ==  xmax && dir < 0 ) )
        {
            xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
        }
        // LR, long way around, counterclockwise
        else if ( yclp[0] ==  ymin && xclp[iclp - 1] ==  xmax && dir > 0 )
        {
            xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
            xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
            xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
        }
        // LR, long way around, clockwise
        else if ( xclp[0] ==  xmax && yclp[iclp - 1] ==  ymin && dir < 0 )
        {
            xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
            xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
            xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
        }
        // UR, PLINT way around
        else if ( ( xclp[0] ==  xmax && yclp[iclp - 1] ==  ymax && dir < 0 ) ||
                  ( yclp[0] ==  ymax && xclp[iclp - 1] ==  xmax && dir > 0 ) )
        {
            xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
        }
        // UR, long way around, counterclockwise
        else if ( xclp[0] ==  xmax && yclp[iclp - 1] ==  ymax && dir > 0 )
        {
            xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
            xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
            xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
        }
        // UR, long way around, clockwise
        else if ( yclp[0] ==  ymax && xclp[iclp - 1] ==  xmax && dir < 0 )
        {
            xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
            xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
            xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
        }
        // UL, PLINT way around
        else if ( ( xclp[0] ==  xmin && yclp[iclp - 1] ==  ymax && dir > 0 ) ||
                  ( yclp[0] ==  ymax && xclp[iclp - 1] ==  xmin && dir < 0 ) )
        {
            xclp[iclp] =  xmin; yclp[iclp] =  ymax; iclp++;
        }
        // UL, long way around, counterclockwise
        else if ( yclp[0] ==  ymax && xclp[iclp - 1] ==  xmin && dir > 0 )
        {
            xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
            xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
            xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
        }
        // UL, long way around, clockwise
        else if ( xclp[0] ==  xmin && yclp[iclp - 1] ==  ymax && dir < 0 )
        {
            xclp[iclp] =  xmax; yclp[iclp] =  ymax; iclp++;
            xclp[iclp] =  xmax; yclp[iclp] =  ymin; iclp++;
            xclp[iclp] =  xmin; yclp[iclp] =  ymin; iclp++;
        }
    }

    // Check for the case that only one side has been crossed
    // (AM) Just checking a single point turns out not to be
    // enough, apparently the crossed_*1 and crossed_*2 variables
    // are not quite what I expected.
    //
    if ( inside_lb + inside_rb + inside_lu + inside_ru == 4 )
    {
        int   dir = circulation( x, y, npts );
        PLINT xlim[4], ylim[4];
        int   insert = -99;
        int   incr   = -99;

        xlim[0] = xmin; ylim[0] = ymin;
        xlim[1] = xmax; ylim[1] = ymin;
        xlim[2] = xmax; ylim[2] = ymax;
        xlim[3] = xmin; ylim[3] = ymax;

        if ( crossed_left + crossed_right + crossed_down + crossed_up == 1 )
        {
            if ( dir > 0 )
            {
                incr   = 1;
                insert = 0 * crossed_left + 1 * crossed_down + 2 * crossed_right +
                         3 * crossed_up;
            }
            else
            {
                incr   = -1;
                insert = 3 * crossed_left + 2 * crossed_up + 1 * crossed_right +
                         0 * crossed_down;
            }
        }

        if ( crossed_left + crossed_right == 2 && crossed_down + crossed_up == 0 )
        {
            if ( xclp[iclp - 1] == xmin )
            {
                if ( dir == 1 )
                {
                    incr   = 1;
                    insert = 0;
                }
                else
                {
                    incr   = -1;
                    insert = 3;
                }
            }
            else
            {
                if ( dir == 1 )
                {
                    incr   = 1;
                    insert = 1;
                }
                else
                {
                    incr   = -1;
                    insert = 2;
                }
            }
        }

        if ( crossed_left + crossed_right == 0 && crossed_down + crossed_up == 2 )
        {
            if ( yclp[iclp - 1] == ymin )
            {
                if ( dir == 1 )
                {
                    incr   = 1;
                    insert = 1;
                }
                else
                {
                    incr   = -1;
                    insert = 0;
                }
            }
            else
            {
                if ( dir == 1 )
                {
                    incr   = 1;
                    insert = 3;
                }
                else
                {
                    incr   = -1;
                    insert = 2;
                }
            }
        }

        for ( i = 0; i < 4; i++ )
        {
            xclp[iclp] =  xlim[insert];
            yclp[iclp] =  ylim[insert];
            iclp++;
            insert += incr;
            if ( insert > 3 )
                insert = 0;
            if ( insert < 0 )
                insert = 3;
        }
    }

    // Draw the sucker
    if ( iclp >= 3 ) *ncpts=iclp;
	    return;
}
//--------------------------------------------------------------------------
// void plP_plfclp()
//
// Fills a polygon within the clip limits.
//--------------------------------------------------------------------------

void
plP_plfclp( PLINT *x, PLINT *y, PLINT npts,
            PLINT xmin, PLINT xmax, PLINT ymin, PLINT ymax,
            void ( *draw )( short *, short *, PLINT ) )
{
	printf("plP_plfclp() discarded.\n");
    PLINT i, x1, x2, y1, y2;
    int   iclp = 0, iout = 2;
    short _xclp[2 * PL_MAXPOLY + 2], _yclp[2 * PL_MAXPOLY + 2];
    short *xclp = NULL, *yclp = NULL;
    int   drawable;
    int   crossed_xmin1 = 0, crossed_xmax1 = 0;
    int   crossed_ymin1 = 0, crossed_ymax1 = 0;
    int   crossed_xmin2 = 0, crossed_xmax2 = 0;
    int   crossed_ymin2 = 0, crossed_ymax2 = 0;
    int   crossed_up    = 0, crossed_down = 0;
    int   crossed_left  = 0, crossed_right = 0;
    int   inside_lb;
    int   inside_lu;
    int   inside_rb;
    int   inside_ru;

    // Must have at least 3 points and draw() specified
    if ( npts < 3 || !draw )
        return;

    if ( npts < PL_MAXPOLY )
    {
        xclp = _xclp;
        yclp = _yclp;
    }
    else
    {
        if ( ( ( xclp = (short *) malloc( (size_t) ( 2 * npts + 2 ) * sizeof ( short ) ) ) == NULL ) ||
             ( ( yclp = (short *) malloc( (size_t) ( 2 * npts + 2 ) * sizeof ( short ) ) ) == NULL ) )
        {
            plexit( "plP_plfclp: Insufficient memory" );
        }
    }
    inside_lb = !notpointinpolygon( npts, x, y, xmin, ymin );
    inside_lu = !notpointinpolygon( npts, x, y, xmin, ymax );
    inside_rb = !notpointinpolygon( npts, x, y, xmax, ymin );
    inside_ru = !notpointinpolygon( npts, x, y, xmax, ymax );

    for ( i = 0; i < npts - 1; i++ )
    {
        x1 = x[i]; x2 = x[i + 1];
        y1 = y[i]; y2 = y[i + 1];

        drawable = ( INSIDE( x1, y1 ) && INSIDE( x2, y2 ) );
        if ( !drawable )
            drawable = !plP_clipline( &x1, &y1, &x2, &y2,
                xmin, xmax, ymin, ymax );

        if ( drawable )
        {
            // Boundary crossing condition -- coming in.
            crossed_xmin2 = ( x1 == xmin ); crossed_xmax2 = ( x1 == xmax );
            crossed_ymin2 = ( y1 == ymin ); crossed_ymax2 = ( y1 == ymax );

            crossed_left  = ( crossed_left || crossed_xmin2 );
            crossed_right = ( crossed_right || crossed_xmax2 );
            crossed_down  = ( crossed_down || crossed_ymin2 );
            crossed_up    = ( crossed_up || crossed_ymax2 );
            iout          = iclp + 2;
            // If the first segment, just add it.

            if ( iclp == 0 )
            {
                xclp[iclp] = (short) x1; yclp[iclp] = (short) y1; iclp++;
                xclp[iclp] = (short) x2; yclp[iclp] = (short) y2; iclp++;
            }

            // Not first point.  If first point of this segment matches up to the
            // previous point, just add it.

            else if ( x1 == (int) xclp[iclp - 1] && y1 == (int) yclp[iclp - 1] )
            {
                xclp[iclp] = (short) x2; yclp[iclp] = (short) y2; iclp++;
            }

            // Otherwise, we need to add both points, to connect the points in the
            // polygon along the clip boundary.  If we encircled a corner, we have
            // to add that first.
            //

            else
            {
                // Treat the case where we encircled two corners:
                // Construct a polygon out of the subset of vertices
                // Note that the direction is important too when adding
                // the extra points
                xclp[iclp + 1] = (short) x2; yclp[iclp + 1] = (short) y2;
                xclp[iclp + 2] = (short) x1; yclp[iclp + 2] = (short) y1;
                iout           = iout - iclp + 1;
                // Upper two
                if ( ( ( crossed_xmin1 && crossed_xmax2 ) ||
                       ( crossed_xmin2 && crossed_xmax1 ) ) &&
                     inside_lu )
                {
                    if ( crossed_xmin1 )
                    {
                        xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
                        xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
                    }
                    else
                    {
                        xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
                        xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
                    }
                }
                // Lower two
                else if ( ( ( crossed_xmin1 && crossed_xmax2 ) ||
                            ( crossed_xmin2 && crossed_xmax1 ) ) &&
                          inside_lb )
                {
                    if ( crossed_xmin1 )
                    {
                        xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
                        xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
                    }
                    else
                    {
                        xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
                        xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
                    }
                }
                // Left two
                else if ( ( ( crossed_ymin1 && crossed_ymax2 ) ||
                            ( crossed_ymin2 && crossed_ymax1 ) ) &&
                          inside_lb )
                {
                    if ( crossed_ymin1 )
                    {
                        xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
                        xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
                    }
                    else
                    {
                        xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
                        xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
                    }
                }
                // Right two
                else if ( ( ( crossed_ymin1 && crossed_ymax2 ) ||
                            ( crossed_ymin2 && crossed_ymax1 ) ) &&
                          inside_rb )
                {
                    if ( crossed_ymin1 )
                    {
                        xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
                        xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
                    }
                    else
                    {
                        xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
                        xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
                    }
                }
                // Now the case where we encircled one corner
                // Lower left
                else if ( ( crossed_xmin1 && crossed_ymin2 ) ||
                          ( crossed_ymin1 && crossed_xmin2 ) )
                {
                    xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
                }
                // Lower right
                else if ( ( crossed_xmax1 && crossed_ymin2 ) ||
                          ( crossed_ymin1 && crossed_xmax2 ) )
                {
                    xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
                }
                // Upper left
                else if ( ( crossed_xmin1 && crossed_ymax2 ) ||
                          ( crossed_ymax1 && crossed_xmin2 ) )
                {
                    xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
                }
                // Upper right
                else if ( ( crossed_xmax1 && crossed_ymax2 ) ||
                          ( crossed_ymax1 && crossed_xmax2 ) )
                {
                    xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
                }

                // Now add current segment.
                xclp[iclp] = (short) x1; yclp[iclp] = (short) y1; iclp++;
                xclp[iclp] = (short) x2; yclp[iclp] = (short) y2; iclp++;
            }

            // Boundary crossing condition -- going out.
            crossed_xmin1 = ( x2 == xmin ); crossed_xmax1 = ( x2 == xmax );
            crossed_ymin1 = ( y2 == ymin ); crossed_ymax1 = ( y2 == ymax );
        }
    }

    // Limit case - all vertices are outside of bounding box.  So just fill entire
    // box, *if* the bounding box is completely encircled.
    //
    if ( iclp == 0 )
    {
        if ( inside_lb )
        {
            xclp[0] = (short) xmin; yclp[0] = (short) ymin;
            xclp[1] = (short) xmax; yclp[1] = (short) ymin;
            xclp[2] = (short) xmax; yclp[2] = (short) ymax;
            xclp[3] = (short) xmin; yclp[3] = (short) ymax;
            xclp[4] = (short) xmin; yclp[4] = (short) ymin;
            ( *draw )( xclp, yclp, 5 );

            if ( xclp != _xclp )
            {
                free( xclp );
                free( yclp );
            }

            return;
        }
    }

    // Now handle cases where fill polygon intersects two sides of the box

    if ( iclp >= 2 )
    {
        int debug = 0;
        int dir   = circulation( x, y, npts );
        if ( debug )
        {
            if ( ( xclp[0] == (short) xmin && xclp[iclp - 1] == (short) xmax ) ||
                 ( xclp[0] == (short) xmax && xclp[iclp - 1] == (short) xmin ) ||
                 ( yclp[0] == (short) ymin && yclp[iclp - 1] == (short) ymax ) ||
                 ( yclp[0] == (short) ymax && yclp[iclp - 1] == (short) ymin ) ||
                 ( xclp[0] == (short) xmin && yclp[iclp - 1] == (short) ymin ) ||
                 ( yclp[0] == (short) ymin && xclp[iclp - 1] == (short) xmin ) ||
                 ( xclp[0] == (short) xmax && yclp[iclp - 1] == (short) ymin ) ||
                 ( yclp[0] == (short) ymin && xclp[iclp - 1] == (short) xmax ) ||
                 ( xclp[0] == (short) xmax && yclp[iclp - 1] == (short) ymax ) ||
                 ( yclp[0] == (short) ymax && xclp[iclp - 1] == (short) xmax ) ||
                 ( xclp[0] == (short) xmin && yclp[iclp - 1] == (short) ymax ) ||
                 ( yclp[0] == (short) ymax && xclp[iclp - 1] == (short) xmin ) )
            {
                printf( "dir=%d, clipped points:\n", dir );
                for ( i = 0; i < iclp; i++ )
                    printf( " x[%d]=%hd y[%d]=%hd", i, xclp[i], i, yclp[i] );
                printf( "\n" );
                printf( "pre-clipped points:\n" );
                for ( i = 0; i < npts; i++ )
                    printf( " x[%d]=%d y[%d]=%d", i, x[i], i, y[i] );
                printf( "\n" );
            }
        }

        // The cases where the fill region is divided 2/2
        // Divided horizontally
        if ( xclp[0] == (short) xmin && xclp[iclp - 1] == (short) xmax )
        {
            if ( dir > 0 )
            {
                xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
                xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
            }
            else
            {
                xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
                xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
            }
        }
        else if ( xclp[0] == (short) xmax && xclp[iclp - 1] == (short) xmin )
        {
            if ( dir > 0 )
            {
                xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
                xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
            }
            else
            {
                xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
                xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
            }
        }

        // Divided vertically
        else if ( yclp[0] == (short) ymin && yclp[iclp - 1] == (short) ymax )
        {
            if ( dir > 0 )
            {
                xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
                xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
            }
            else
            {
                xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
                xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
            }
        }
        else if ( yclp[0] == (short) ymax && yclp[iclp - 1] == (short) ymin )
        {
            if ( dir > 0 )
            {
                xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
                xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
            }
            else
            {
                xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
                xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
            }
        }

        // The cases where the fill region is divided 3/1 --
        //    LL           LR           UR           UL
        // +-----+      +-----+      +-----+      +-----+
        // |     |      |     |      |    \|      |/    |
        // |     |      |     |      |     |      |     |
        // |\    |      |    /|      |     |      |     |
        // +-----+      +-----+      +-----+      +-----+
        //
        // Note when we go the long way around, if the direction is reversed the
        // three vertices must be visited in the opposite order.
        //
        // LL, short way around
        else if ( ( xclp[0] == (short) xmin && yclp[iclp - 1] == (short) ymin && dir < 0 ) ||
                  ( yclp[0] == (short) ymin && xclp[iclp - 1] == (short) xmin && dir > 0 ) )
        {
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
        }
        // LL, long way around, counterclockwise
        else if ( ( xclp[0] == (short) xmin && yclp[iclp - 1] == (short) ymin && dir > 0 ) )
        {
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
        }
        // LL, long way around, clockwise
        else if ( ( yclp[0] == ymin && xclp[iclp - 1] == xmin && dir < 0 ) )
        {
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
        }
        // LR, short way around
        else if ( ( xclp[0] == (short) xmax && yclp[iclp - 1] == (short) ymin && dir > 0 ) ||
                  ( yclp[0] == (short) ymin && xclp[iclp - 1] == (short) xmax && dir < 0 ) )
        {
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
        }
        // LR, long way around, counterclockwise
        else if ( yclp[0] == (short) ymin && xclp[iclp - 1] == (short) xmax && dir > 0 )
        {
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
        }
        // LR, long way around, clockwise
        else if ( xclp[0] == (short) xmax && yclp[iclp - 1] == (short) ymin && dir < 0 )
        {
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
        }
        // UR, short way around
        else if ( ( xclp[0] == (short) xmax && yclp[iclp - 1] == (short) ymax && dir < 0 ) ||
                  ( yclp[0] == (short) ymax && xclp[iclp - 1] == (short) xmax && dir > 0 ) )
        {
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
        }
        // UR, long way around, counterclockwise
        else if ( xclp[0] == (short) xmax && yclp[iclp - 1] == (short) ymax && dir > 0 )
        {
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
        }
        // UR, long way around, clockwise
        else if ( yclp[0] == (short) ymax && xclp[iclp - 1] == (short) xmax && dir < 0 )
        {
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
        }
        // UL, short way around
        else if ( ( xclp[0] == (short) xmin && yclp[iclp - 1] == (short) ymax && dir > 0 ) ||
                  ( yclp[0] == (short) ymax && xclp[iclp - 1] == (short) xmin && dir < 0 ) )
        {
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymax; iclp++;
        }
        // UL, long way around, counterclockwise
        else if ( yclp[0] == (short) ymax && xclp[iclp - 1] == (short) xmin && dir > 0 )
        {
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
        }
        // UL, long way around, clockwise
        else if ( xclp[0] == (short) xmin && yclp[iclp - 1] == (short) ymax && dir < 0 )
        {
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymax; iclp++;
            xclp[iclp] = (short) xmax; yclp[iclp] = (short) ymin; iclp++;
            xclp[iclp] = (short) xmin; yclp[iclp] = (short) ymin; iclp++;
        }
    }

    // Check for the case that only one side has been crossed
    // (AM) Just checking a single point turns out not to be
    // enough, apparently the crossed_*1 and crossed_*2 variables
    // are not quite what I expected.
    //
    if ( inside_lb + inside_rb + inside_lu + inside_ru == 4 )
    {
        int   dir = circulation( x, y, npts );
        PLINT xlim[4], ylim[4];
        int   insert = -99;
        int   incr   = -99;

        xlim[0] = xmin; ylim[0] = ymin;
        xlim[1] = xmax; ylim[1] = ymin;
        xlim[2] = xmax; ylim[2] = ymax;
        xlim[3] = xmin; ylim[3] = ymax;

        if ( crossed_left + crossed_right + crossed_down + crossed_up == 1 )
        {
            if ( dir > 0 )
            {
                incr   = 1;
                insert = 0 * crossed_left + 1 * crossed_down + 2 * crossed_right +
                         3 * crossed_up;
            }
            else
            {
                incr   = -1;
                insert = 3 * crossed_left + 2 * crossed_up + 1 * crossed_right +
                         0 * crossed_down;
            }
        }

        if ( crossed_left + crossed_right == 2 && crossed_down + crossed_up == 0 )
        {
            if ( xclp[iclp - 1] == xmin )
            {
                if ( dir == 1 )
                {
                    incr   = 1;
                    insert = 0;
                }
                else
                {
                    incr   = -1;
                    insert = 3;
                }
            }
            else
            {
                if ( dir == 1 )
                {
                    incr   = 1;
                    insert = 1;
                }
                else
                {
                    incr   = -1;
                    insert = 2;
                }
            }
        }

        if ( crossed_left + crossed_right == 0 && crossed_down + crossed_up == 2 )
        {
            if ( yclp[iclp - 1] == ymin )
            {
                if ( dir == 1 )
                {
                    incr   = 1;
                    insert = 1;
                }
                else
                {
                    incr   = -1;
                    insert = 0;
                }
            }
            else
            {
                if ( dir == 1 )
                {
                    incr   = 1;
                    insert = 3;
                }
                else
                {
                    incr   = -1;
                    insert = 2;
                }
            }
        }

        for ( i = 0; i < 4; i++ )
        {
            xclp[iclp] = (short) xlim[insert];
            yclp[iclp] = (short) ylim[insert];
            iclp++;
            insert += incr;
            if ( insert > 3 )
                insert = 0;
            if ( insert < 0 )
                insert = 3;
        }
    }

    // Draw the sucker
    if ( iclp >= 3 )
        ( *draw )( xclp, yclp, iclp );

    if ( xclp != _xclp )
    {
        free( xclp );
        free( yclp );
    }
}

//--------------------------------------------------------------------------
// int circulation()
//
// Returns the circulation direction for a given polyline: positive is
// counterclockwise, negative is clockwise (right hand rule).
//
// Used to get the circulation of the fill polygon around the bounding box,
// when the fill polygon is larger than the bounding box.  Counts left
// (positive) vs right (negative) hand turns using a cross product, instead of
// performing all the expensive trig calculations needed to get this 100%
// correct.  For the fill cases encountered in plplot, this treatment should
// give the correct answer most of the time, by far.  When used with plshades,
// the typical return value is 3 or -3, since 3 turns are necessary in order
// to complete the fill region.  Only for really oddly shaped fill regions
// will it give the wrong answer.
//
// AM:
// Changed the computation: use the outer product to compute the surface
// area, the sign determines if the polygon is followed clockwise or
// counterclockwise. This is more reliable. Floating-point numbers
// are used to avoid overflow.
//--------------------------------------------------------------------------

int
circulation( PLINT *x, PLINT *y, PLINT npts )
{
    PLFLT xproduct;
    int direction = 0;
    PLFLT x1, y1, x2, y2, x3, y3;
    int i;

    xproduct = 0.0;
    x1       = x[0];
    y1       = y[0];
    for ( i = 1; i < npts - 2; i++ )
    {
        x2       = x[i + 1];
        y2       = y[i + 1];
        x3       = x[i + 2];
        y3       = y[i + 2];
        xproduct = xproduct + ( x2 - x1 ) * ( y3 - y2 ) - ( y2 - y1 ) * ( x3 - x2 );
    }

    if ( xproduct > 0.0 )
        direction = 1;
    if ( xproduct < 0.0 )
        direction = -1;
    return direction;
}


// PLFLT wrapper for !notpointinpolygon.
int
plP_pointinpolygon( PLINT n, PLFLT_VECTOR x, PLFLT_VECTOR y, PLFLT xp, PLFLT yp )
{
    int i, return_value;
    PLINT *xint, *yint;
    PLFLT xmaximum = fabs( xp ), ymaximum = fabs( yp ), xscale, yscale;
    if ( ( xint = (PLINT *) malloc( (size_t) n * sizeof ( PLINT ) ) ) == NULL )
    {
        plexit( "PlP_pointinpolygon: Insufficient memory" );
    }
    if ( ( yint = (PLINT *) malloc( (size_t) n * sizeof ( PLINT ) ) ) == NULL )
    {
        plexit( "PlP_pointinpolygon: Insufficient memory" );
    }
    for ( i = 0; i < n; i++ )
    {
        xmaximum = MAX( xmaximum, fabs( x[i] ) );
        ymaximum = MAX( ymaximum, fabs( y[i] ) );
    }
    xscale = 1.e8 / xmaximum;
    yscale = 1.e8 / ymaximum;
    for ( i = 0; i < n; i++ )
    {
        xint[i] = (PLINT) ( xscale * x[i] );
        yint[i] = (PLINT) ( yscale * y[i] );
    }
    return_value = !notpointinpolygon( n, xint, yint,
        (PLINT) ( xscale * xp ), (PLINT) ( yscale * yp ) );
    free( xint );
    free( yint );
    return return_value;
}
//--------------------------------------------------------------------------
// int notpointinpolygon()
//
// Returns 0, 1, or 2 depending on whether the test point is definitely
// inside, near the border, or definitely outside the polygon.
// Notes:
// This "Ray casting algorithm" has been described in
// http://en.wikipedia.org/wiki/Point_in_polygon.
// Logic still needs to be inserted to take care of the "ray passes
// through vertex" problem in a numerically robust way.
//--------------------------------------------------------------------------

// Temporary until get rid of old code altogether.
#define NEW_NOTPOINTINPOLYGON_CODE
static int
notpointinpolygon( PLINT n, PLINT_VECTOR x, PLINT_VECTOR y, PLINT xp, PLINT yp )
{
#ifdef NEW_NOTPOINTINPOLYGON_CODE
    int i, im1, ifnotcrossed;
    int count_crossings = 0;
    PLINT xmin, xout, yout, xintersect, yintersect;


    // Determine a point outside the polygon

    xmin = x[0];
    xout = x[0];
    yout = y[0];
    for ( i = 1; i < n; i++ )
    {
        xout = MAX( xout, x[i] );
        xmin = MIN( xmin, x[i] );
    }
    // + 10 to make sure completely outside.
    xout = xout + ( xout - xmin ) + 10;

    // Determine whether the line between (xout, yout) and (xp, yp) intersects
    // one of the polygon segments.

    im1 = n - 1;
    for ( i = 0; i < n; i++ )
    {
        if ( !( x[im1] == x[i] && y[im1] == y[i] ) )
        {
            ifnotcrossed = notcrossed( &xintersect, &yintersect,
                x[im1], y[im1], x[i], y[i],
                xp, yp, xout, yout );

            if ( !ifnotcrossed )
                count_crossings++;
            else if ( ifnotcrossed & ( PL_NEAR_A1 | PL_NEAR_A2 | PL_NEAR_B1 | PL_NEAR_B2 ) )
                return 1;
        }
        im1 = i;
    }

    // return 0 if the test point is definitely inside
    // (count_crossings odd), return 1 if the test point is near (see
    // above logic), and return 2 if the test point is definitely
    // outside the border (count_crossings even).
    if ( ( count_crossings % 2 ) == 1 )
        return 0;
    else
        return 2;
}
#else // NEW_NOTPOINTINPOLYGON_CODE
    int i;
    int count_crossings;
    PLFLT x1, y1, x2, y2, xpp, ypp, xout, yout, xmax;
    PLFLT xvp, yvp, xvv, yvv, xv1, yv1, xv2, yv2;
    PLFLT inprod1, inprod2;

    xpp = (PLFLT) xp;
    ypp = (PLFLT) yp;

    count_crossings = 0;


    // Determine a point outside the polygon

    xmax = x[0];
    xout = x[0];
    yout = y[0];
    for ( i = 0; i < n; i++ )
    {
        if ( xout > x[i] )
        {
            xout = x[i];
        }
        if ( xmax < x[i] )
        {
            xmax = x[i];
        }
    }
    xout = xout - ( xmax - xout );

    // Determine for each side whether the line segment between
    // our two points crosses the vertex

    xpp = (PLFLT) xp;
    ypp = (PLFLT) yp;

    xvp = xpp - xout;
    yvp = ypp - yout;

    for ( i = 0; i < n; i++ )
    {
        x1 = (PLFLT) x[i];
        y1 = (PLFLT) y[i];
        if ( i < n - 1 )
        {
            x2 = (PLFLT) x[i + 1];
            y2 = (PLFLT) y[i + 1];
        }
        else
        {
            x2 = (PLFLT) x[0];
            y2 = (PLFLT) y[0];
        }

        // Skip zero-length segments
        if ( x1 == x2 && y1 == y2 )
        {
            continue;
        }

        // Line through the two fixed points:
        // Are x1 and x2 on either side?
        xv1     = x1 - xout;
        yv1     = y1 - yout;
        xv2     = x2 - xout;
        yv2     = y2 - yout;
        inprod1 = xv1 * yvp - yv1 * xvp; // Well, with the normal vector
        inprod2 = xv2 * yvp - yv2 * xvp;
        if ( inprod1 * inprod2 >= 0.0 )
        {
            // No crossing possible!
            continue;
        }

        // Line through the two vertices:
        // Are xout and xpp on either side?
        xvv     = x2 - x1;
        yvv     = y2 - y1;
        xv1     = xpp - x1;
        yv1     = ypp - y1;
        xv2     = xout - x1;
        yv2     = yout - y1;
        inprod1 = xv1 * yvv - yv1 * xvv;
        inprod2 = xv2 * yvv - yv2 * xvv;
        if ( inprod1 * inprod2 >= 0.0 )
        {
            // No crossing possible!
            continue;
        }

        // We do have a crossing
        count_crossings++;
    }

    // Return the result: an even number of crossings means the
    // point is outside the polygon

    return !( count_crossings % 2 );
}
#endif // NEW_NOTPOINTINPOLYGON_CODE

#define MAX_RECURSION_DEPTH    10


// Returns a 0 status code
// if the two line segments A, and B defined
// by their end points (xA1, yA1, xA2, yA2, xB1, yB1, xB2, and yB2)
// definitely (i.e., intersection point is not near the ends of either
// of the line segments) cross each other.  Otherwise, return a status
// code specifying the type of non-crossing (i.e., completely
// separate, near one of the ends, parallel).
// Only if status = 0, return the actual
// intersection via the argument list pointers to
// xintersect and yintersect.

int
notcrossed( PLINT * xintersect, PLINT * yintersect,
            PLINT xA1, PLINT yA1, PLINT xA2, PLINT yA2,
            PLINT xB1, PLINT yB1, PLINT xB2, PLINT yB2 )
{
    PLFLT factor, factor_NBCC, fxintersect, fyintersect;
    // These variables are PLFLT not for precision, but to
    // avoid integer overflows if they were typed as PLINT.
    PLFLT xA2A1, yA2A1, xB2B1, yB2B1;
    PLFLT xB1A1, yB1A1, xB2A1, yB2A1;
    PLINT status = 0;
    //
    // Two linear equations to be solved for x and y.
    // y = ((x - xA1)*yA2 + (xA2 - x)*yA1)/(xA2 - xA1)
    // y = ((x - xB1)*yB2 + (xB2 - x)*yB1)/(xB2 - xB1)
    //
    // Transform those two equations to coordinate system with origin
    // at (xA1, yA1).
    // y' = x'*yA2A1/xA2A1
    // y' = ((x' - xB1A1)*yB2A1 + (xB2A1 - x')*yB1A1)/xB2B1
    // ==>
    // x' = -(
    // (-xB1A1*yB2A1 + xB2A1*yB1A1)/xB2B1)/
    // (yB2B1/xB2B1 - yA2A1/xA2A1)
    // = (xB1A1*yB2A1 - xB2A1*yB1A1)*xA2A1/
    // (xA2A1*yB2B1 - yA2A1*xB2B1)
    //
    //

    xA2A1 = xA2 - xA1;
    yA2A1 = yA2 - yA1;
    xB2B1 = xB2 - xB1;
    yB2B1 = yB2 - yB1;

    factor      = xA2A1 * yB2B1 - yA2A1 * xB2B1;
    factor_NBCC = PL_NBCC * ( fabs( xA2A1 ) + fabs( yB2B1 ) + fabs( yA2A1 ) + fabs( xB2B1 ) );
    if ( fabs( factor ) <= factor_NBCC )
    {
        if ( fabs( factor ) > 0. )
            status = status | PL_NEAR_PARALLEL;
        else
            status = status | PL_PARALLEL;
    }
    else
    {
        xB1A1 = xB1 - xA1;
        yB1A1 = yB1 - yA1;
        xB2A1 = xB2 - xA1;
        yB2A1 = yB2 - yA1;

        factor      = ( xB1A1 * yB2A1 - yB1A1 * xB2A1 ) / factor;
        fxintersect = factor * xA2A1 + xA1;
        fyintersect = factor * yA2A1 + yA1;
        // The "redundant" x and y segment range checks (which include near the
        // end points) are needed for the vertical and the horizontal cases.
        if ( ( BETW_NBCC( fxintersect, xA1, xA2 ) && BETW_NBCC( fyintersect, yA1, yA2 ) ) &&
             ( BETW_NBCC( fxintersect, xB1, xB2 ) && BETW_NBCC( fyintersect, yB1, yB2 ) ) )
        {
            // The intersect is close (within +/- PL_NBCC) to an end point or
            // corresponds to a definite crossing of the two line segments.
            // Find out which.
            if ( fabs( fxintersect - xA1 ) <= PL_NBCC && fabs( fyintersect - yA1 ) <= PL_NBCC )
                status = status | PL_NEAR_A1;
            else if ( fabs( fxintersect - xA2 ) <= PL_NBCC && fabs( fyintersect - yA2 ) <= PL_NBCC )
                status = status | PL_NEAR_A2;
            else if ( fabs( fxintersect - xB1 ) <= PL_NBCC && fabs( fyintersect - yB1 ) <= PL_NBCC )
                status = status | PL_NEAR_B1;
            else if ( fabs( fxintersect - xB2 ) <= PL_NBCC && fabs( fyintersect - yB2 ) <= PL_NBCC )
                status = status | PL_NEAR_B2;
            // N.B. if none of the above conditions hold then status remains at
            // zero to signal we have a definite crossing.
        }
        else
            status = status | PL_NOT_CROSSED;
    }
    if ( !status )
    {
        *xintersect = (PLINT) fxintersect;
        *yintersect = (PLINT) fyintersect;
    }

    return status;
}
