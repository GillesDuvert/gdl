// ListContour.cpp: implementation of the CListContour class.
//
//////////////////////////////////////////////////////////////////////

// #include "stdafx.h"
#include <list>

#include "ofxContourPlot.h"
#include "ListContour.h"

// #ifdef _DEBUG
// #undef THIS_FILE
// static char THIS_FILE[]=__FILE__;
// #define new DEBUG_NEW
// #endif

//////////////////////////////////////////////////////////////////////
// Construction/Destruction
//////////////////////////////////////////////////////////////////////

CListContour::CListContour()
: CContour()
{
}

CListContour::~CListContour()
{
	CleanMemory();
}

void CListContour::Generate()
{
	// generate line strips
	CContour::Generate();
	// compact strips
	CompactStrips();
}

void CListContour::InitMemory()
{
	CContour::InitMemory();
	
	CLineStripList::iterator pos;
	CLineStrip* pStrip;
	
	if (!m_vStripLists.empty())
	{
		unsigned int i;
		// reseting lists
		// ASSERT(m_vStripLists.size() == GetNPlanes());
		for (i=0;i<GetNPlanes();i++)
		{
			for (pos = m_vStripLists[i].begin(); pos!=m_vStripLists[i].end() ; pos++)
			{
				pStrip=(*pos);
				// ASSERT(pStrip);

				pStrip->clear();
				delete pStrip;
			}
			m_vStripLists[i].clear();
		}
	}
	else
		m_vStripLists.resize(GetNPlanes());
}

void CListContour::CleanMemory()
{
	CContour::CleanMemory();
	
	CLineStripList::iterator pos;
	CLineStrip* pStrip;
	unsigned int i;

	// reseting lists
	// ASSERT(m_vStripLists.size() == GetNPlanes());
	for (i=0;i<GetNPlanes();i++)
	{
		for (pos=m_vStripLists[i].begin(); pos!=m_vStripLists[i].end();pos++)
		{
			pStrip=(*pos);
			// ASSERT(pStrip);
			pStrip->clear();
			delete pStrip;
		}
		m_vStripLists[i].clear();
	}
}

void CListContour::ExportLine(int iPlane,int x1, int y1, int x2, int y2)
{
	// ASSERT(iPlane>=0);
	// ASSERT(iPlane<GetNPlanes());
	
	// check that the two points are not at the beginning or end of the  some line strip
	unsigned int i1=y1*(m_iColSec+1)+x1;
	unsigned int i2=y2*(m_iColSec+1)+x2;
	
	CLineStrip* pStrip;
	
	CLineStripList::iterator pos;
	bool added=FALSE;
	for(pos=m_vStripLists[iPlane].begin(); pos!=m_vStripLists[iPlane].end() && !added; pos++)
	{
		pStrip=(*pos);
		// ASSERT(pStrip);
		// check if points are appendable to this strip
		if (i1==pStrip->front())
		{
			pStrip->insert(pStrip->begin(),i2);
			return;
		}
		if (i1==pStrip->back())
		{
			pStrip->insert(pStrip->end(),i2);
			return;
		}
		if (i2==pStrip->front())
		{
			pStrip->insert(pStrip->begin(),i1);
			return;
		}
		if (i2==pStrip->back())
		{
			pStrip->insert(pStrip->end(),i1);
			return;
		}
	}
	
	// segment was not part of any line strip, creating new one
	pStrip=new CLineStrip;
	pStrip->insert(pStrip->begin(),i1);
	pStrip->insert(pStrip->end(),i2);
	m_vStripLists[iPlane].insert(m_vStripLists[iPlane].begin(),pStrip);
}

bool CListContour::ForceMerge(CLineStrip* pStrip1, CLineStrip* pStrip2) 
{
	
	CLineStrip::iterator pos;
	CLineStrip::reverse_iterator rpos;
	
	if (pStrip2->empty())
		return false;
	
	double x[4], y[4], weldDist;
	int index;
	index = pStrip1->front();
	x[0] = GetXi(index);
	y[0] = GetYi(index);
	index = pStrip1->back();
	x[1] = GetXi(index);
	y[1] = GetYi(index);
	index = pStrip2->front();
	x[2] = GetXi(index);
	y[2] = GetYi(index);
	index = pStrip2->back();
	x[3] = GetXi(index);
	y[3] = GetYi(index);
	
	weldDist = 10*(m_dDx*m_dDx+m_dDy*m_dDy);
	
	if ((x[1]-x[2])*(x[1]-x[2])+(y[1]-y[2])*(y[1]-y[2])< weldDist)
    {
		for (pos=pStrip2->begin(); pos!=pStrip2->end();pos++)
		{
			index=(*pos);
			// ASSERT(index>=0);
			pStrip1->insert(pStrip1->end(),index);
		}
		pStrip2->clear();
		return true;
    }
	
	if ((x[3]-x[0])*(x[3]-x[0])+(y[3]-y[0])*(y[3]-y[0])< weldDist)
    {
		for (rpos=pStrip2->rbegin(); rpos!=pStrip2->rend();rpos++)
		{
			index=(*rpos);
			// ASSERT(index>=0);
			pStrip1->insert(pStrip1->begin(),index);
		}
		pStrip2->clear();
		return true;
    }
	
	if ((x[1]-x[3])*(x[1]-x[3])+(y[1]-y[3])*(y[1]-y[3])< weldDist)
    {
		for (rpos=pStrip2->rbegin(); rpos!=pStrip2->rend();rpos++)
		{
			index=(*rpos);
			// ASSERT(index>=0);
			pStrip1->insert(pStrip1->end(),index);
		}
		pStrip2->clear();
		return true;
    }

	if ((x[0]-x[2])*(x[0]-x[2])+(y[0]-y[2])*(y[0]-y[2])< weldDist)
    {
		for (pos=pStrip2->begin(); pos!=pStrip2->end();pos++)
		{
			index=(*pos);
			// ASSERT(index>=0);
			pStrip1->insert(pStrip1->begin(),index);
		}
		pStrip2->clear();
		return true;
    }

	return false;
}

bool CListContour::MergeStrips(CLineStrip* pStrip1, CLineStrip* pStrip2)
{
	CLineStrip::iterator pos;
	CLineStrip::reverse_iterator rpos;
	if (pStrip2->empty())
		return false;
	
	int index;

	// debugging stuff
	if (pStrip2->front()==pStrip1->front())
    {
		// retreiving first element
		pStrip2->pop_front();
		// adding the rest to strip1
		for (pos=pStrip2->begin(); pos!=pStrip2->end();pos++)
		{
			index=(*pos);
			// ASSERT(index>=0);
			pStrip1->insert(pStrip1->begin(),index);
		}
		pStrip2->clear();
		return true;
    }
	
	if (pStrip2->front()==pStrip1->back())
    {
		pStrip2->pop_front();
		// adding the rest to strip1
		for (pos=pStrip2->begin(); pos!=pStrip2->end();pos++)
		{
			index=(*pos);
			// ASSERT(index>=0);
			pStrip1->insert(pStrip1->end(),index);
		}
		pStrip2->clear();
		return true;
    }
	
	if (pStrip2->back()==pStrip1->front())
    {
		pStrip2->pop_back();
		// adding the rest to strip1
		for (rpos=pStrip2->rbegin(); rpos!=pStrip2->rend();rpos++)
		{
			index=(*rpos);
			// ASSERT(index>=0);
			pStrip1->insert(pStrip1->begin(),index);
		}
		pStrip2->clear();
		return true;
    }
	
	if (pStrip2->back()==pStrip1->back())
    {
		pStrip2->pop_back();
		// adding the rest to strip1
		for (rpos=pStrip2->rbegin(); rpos!=pStrip2->rend();rpos++)
		{
			index=(*rpos);
			// ASSERT(index>=0);
			pStrip1->insert(pStrip1->end(),index);
		}
		pStrip2->clear();
		return true;
    }
	
	return false;
}

void CListContour::CompactStrips()
{
	CLineStrip* pStrip;
	CLineStrip* pStripBase;
	unsigned int i;
	CLineStripList::iterator pos,pos2;
	CLineStripList newList;
	bool again, changed;	
	
	const double weldDist = 10*(m_dDx*m_dDx+m_dDy*m_dDy);

	// ASSERT(m_vStripLists.size() == GetNPlanes());
	for (i=0;i<GetNPlanes();i++)
	{
		again=true;
		while(again)
		{
			// REPEAT COMPACT PROCESS UNTILL LAST PROCESS MAKES NO CHANGE
			
			again=false;
			// building compacted list
			// ASSERT(newList.empty());
			for (pos=m_vStripLists[i].begin(); pos!=m_vStripLists[i].end();pos++)
			{
				pStrip=(*pos);
				for (pos2=newList.begin(); pos2!=newList.end();pos2++)
				{
					pStripBase=(*pos2);
					changed=MergeStrips(pStripBase,pStrip);
					if (changed)
						again=true;
					if (pStrip->empty())
						break;
				}
				if (pStrip->empty())
					delete pStrip;
				else
					newList.insert(newList.begin(),pStrip);
			}
			
			
			// deleting old list
			m_vStripLists[i].clear();
			// Copying all
			for (pos2=newList.begin(); pos2 != newList.end(); pos2++)
			{
				pStrip=(*pos2);
				CLineStrip::iterator pos1 = pStrip->begin(),pos3;
				while (pos1!=pStrip->end()) 
				{
					pos3 = pos1; 
					pos3++;
					if ( (*pos1) == (*pos3)) pStrip->erase(pos3);
				    pos1++;
				}
				
				//if (!(pStrip->front()==pStrip->back() && pStrip->size()==2))
				if (pStrip->size()!=1) 	
					m_vStripLists[i].insert(m_vStripLists[i].begin(),pStrip );
				else 
					delete pStrip;
			}
			// emptying temp list
			newList.clear();
			
		} // OF WHILE(AGAIN) (LAST COMPACT PROCESS MADE NO CHANGES)
		

//        GD: the following is in error somewhere and besides is not needed.
        // "n=32 & a=BESELJ(SHIFT(DIST(n), n/2, n/2)/2, 0) & contour,a,nlev=20,/fill" would loop forever.
        
//		if (m_vStripLists[i].empty())
//			continue;
//		///////////////////////////////////////////////////////////////////////
//		// compact more
//		int Nstrip,j,index,count;
//
//		Nstrip = m_vStripLists[i].size(); 
//		std::vector<bool> closed(Nstrip);
//		double x,y;
//
//		// First let's find the open and closed lists in m_vStripLists
//		for(pos2 = m_vStripLists[i].begin(), j=0, count=0; pos2 != m_vStripLists[i].end(); pos2++, j++) 
//		{
//			pStrip = (*pos2);
//
//			// is it open ?
//			if (pStrip->front() != pStrip->back()) 
//			{
//				index = pStrip->front();
//				x = GetXi(index); y = GetYi(index);
//				index = pStrip->back();
//				x -= GetXi(index); y -= GetYi(index);
//				
//				// is it "almost closed" ?
//				if ( x*x+y*y < weldDist)
//					closed[j] = true; 
//				else 
//				{ 
//					closed[j] = false; 
//					// updating not closed counter...
//					count ++; 
//				}
//			} 
//			else 
//				closed[j] = true;
//		}
//		
//		// is there any open strip ?
//		if (count > 1) 
//		{ 
//			// Merge the open strips into NewList
//			pos = m_vStripLists[i].begin();
//			for(j=0;j<Nstrip;j++) 
//			{
//				if (closed[j] == false ) 
//				{
//					pStrip = (*pos);
//					newList.insert(newList.begin(),pStrip);	
//					pos = m_vStripLists[i].erase(pos);
//				}
//				else 
//					pos ++;
//			}
//			
//			// are they open strips to process ?
//			while(newList.size()>1) 
//			{
//				pStripBase = newList.front();
//				
//				// merge the rest to pStripBase
//				again = true;
//				while (again) 
//				{
//					again = false;
//					pos = newList.begin(); 
//					for(pos++; pos!=newList.end();) 
//					{
//						pStrip = (*pos);
//						changed = ForceMerge(pStripBase,pStrip);
//						if (changed) 
//						{ 
//							again = true;
//							delete pStrip;
//							pos = newList.erase(pos);
//						} 
//						else 
//							pos ++;
//					}		      
//				} // while(again)
//				
//				index = pStripBase->front();
//				x = GetXi(index); y = GetYi(index);
//				index = pStripBase->back();
//				x -= GetXi(index); y -= GetYi(index);
//				
//				// if pStripBase is closed or not
//				if (x*x+y*y < weldDist) 
//				{
//					m_vStripLists[i].insert(m_vStripLists[i].begin(),pStripBase);
//					newList.pop_front();
//				} 
//				else 
//				{			
//					if (OnBoundary(pStripBase)) 
//					{
//						// TRACE(_T("# open strip ends on boundary, continue.\n"));
//						m_vStripLists[i].insert(m_vStripLists[i].begin(),pStripBase);
//						newList.pop_front();
//					} 
//					else 
//					{
//						// TRACE(_T("unpaird open strip at 1!"));
////						exit(0);
//					}
//				}
//			} // while(newList.size()>1);
//
//
//			if (newList.size() ==1) 
//			{
//				pStripBase = newList.front();
//				if (OnBoundary(pStripBase)) 
//				{
//					// TRACE(_T("# open strip ends on boundary, continue.\n"));
//					m_vStripLists[i].insert(m_vStripLists[i].begin(),pStripBase);
//					newList.pop_front();
//				} 
//				else 
//				{
//					// TRACE(_T("unpaird open strip at 2!"));
//					DumpPlane(i);
////					exit(0);
//				}
//			}
//			
//			newList.clear();
//			
//		} 
//		else if (count == 1) 
//		{
//			pos = m_vStripLists[i].begin();
//			for(j=0;j<Nstrip;j++) 
//			{
//				if (closed[j] == false ) 
//				{
//					pStripBase = (*pos);
//					break;
//				}
//				pos ++;
//			}
//			if (OnBoundary(pStripBase)) 
//			{
//				// TRACE(_T("# open strip ends on boundary, continue.\n"));
//			} 
//			else 
//			{
//				// TRACE(_T("unpaird open strip at 3!"));
//				DumpPlane(i);
////				exit(0);
//			}
//		}

		//////////////////////////////////////////////////////////////////////////////////////////////////
	}
}


bool CListContour::OnBoundary(CLineStrip* pStrip) 
{
	bool e1,e2;

	int index = pStrip->front();
	double x = GetXi(index), y = GetYi(index);
	if (x==m_pLimits[0] || x == m_pLimits[1] || 
		y == m_pLimits[2] || y == m_pLimits[3])
		e1 = true;
	else 
		e1 = false;
	
	index = pStrip->back();
	x = GetXi(index); y = GetYi(index);
	if (x==m_pLimits[0] || x == m_pLimits[1] || 
		y == m_pLimits[2] || y == m_pLimits[3])
		e2 = true;
	else 
		e2 = false;
	
	return (e1 && e2);
}

void CListContour::DumpPlane(unsigned int iPlane) const
{
	CLineStripList::const_iterator pos;
	unsigned int i;
	CLineStrip* pStrip;
	
	// ASSERT(iPlane>=0);
	// ASSERT(iPlane<GetNPlanes());
	// TRACE(_T("Level : %d"),GetPlane(iPlane));
	
	// TRACE(_T("Number of strips : %d\r\n"),m_vStripLists[iPlane].size());
	// TRACE(_T("i np start end xstart ystart xend yend\r\n"));
	for (pos = m_vStripLists[iPlane].begin(), i=0; pos != m_vStripLists[iPlane].end(); pos++, i++)
	{
		pStrip=*pos;
		// ASSERT(pStrip);
		// TRACE(_T("%d %d %d %d %g %g %g %g\r\n"),i,pStrip->size(),pStrip->front(),pStrip->back(),
			// GetXi(pStrip->front()),GetYi(pStrip->front()),
			// GetXi(pStrip->back()),GetYi(pStrip->back()) );
	}
}

//#include <vector>
//#include <algorithm>
//#include <cmath>



struct BBox {
    double min_x, min_y, max_x, max_y;

    bool contains(const BBox& other) const {
        return min_x <= other.min_x && max_x >= other.max_x &&
               min_y <= other.min_y && max_y >= other.max_y;
    }
};

struct ContourInfo {
    int original_index;
    BBox bbox;
    double area;
//    const std::vector<Point>* points;
};

//// Fast Ray-Casting Point-in-Polygon test
//bool isPointInPolygon(Point p, const std::vector<Point>& poly) {
//    bool inside = false;
//    size_t n = poly.size();
//    for (size_t i = 0, j = n - 1; i < n; j = i++) {
//        if (((poly[i].y > p.y) != (poly[j].y > p.y)) &&
//            (p.x < (poly[j].x - poly[i].x) * (p.y - poly[i].y) / (poly[j].y - poly[i].y) + poly[i].x)) {
//            inside = !inside;
//        }
//    }
//    return inside;
//}

//// Returns indices of all contours that are enclosed by at least one other contour
//std::vector<size_t> CListContour::findEnclosedContours(CLineStrip* contours) {
//    size_t n = contours.size();
//    std::vector<ContourInfo> items;
//    items.reserve(n);
//    double x,y,x0,y0;
//    // 1. Precompute BBoxes and Areas
//    for (size_t i = 0; i < n; ++i) {
//        const auto& poly = contours[i];
//        if (poly.size() < 3) continue;
//        x0 =  GetXi(poly[0]);
//        y0 =  GetYi(poly[0]);
//        BBox box{x0, y0, x0, y0};
//        double area = 0.0;
//
//        for (size_t j = 0, k = poly.size() - 1; j < poly.size(); k = j++) {
//            box.min_x = std::min(box.min_x, x0);
//            box.min_y = std::min(box.min_y, y0);
//            box.max_x = std::max(box.max_x, x0);
//            box.max_y = std::max(box.max_y, y0);
//            x =  GetXi(poly[k]);
//            y =  GetYi(poly[k]);
//            area += (x + x0) * (y - y0);
//            y0=y;
//            x0=x;
//        }
//        std::cerr<<"contour "<<i<<", area; "<<std::abs(area * 0.5)<<std::endl;
//        items.push_back({i, box, std::abs(area * 0.5), &poly});
//    }
//
//    // 2. Sort descending by area
//    std::sort(items.begin(), items.end(), [](const ContourInfo& a, const ContourInfo& b) {
//        return a.area > b.area;
//    });
//
//    std::vector<size_t> enclosed_indices;
//
//    // 3. Test each contour against strictly larger contours
//    for (size_t i = 1; i < items.size(); ++i) {
//        const auto& inner = items[i];
//        Point test_pt = (*inner.points)[0];
//
//        // Iterate backwards (from closest larger area up to largest)
//        // Checking closest larger areas first hits the immediate parent fastest
//        for (size_t j = i; j-- > 0; ) {
//            const auto& outer = items[j];
//            
//            // Fast AABB rejection
//            if (!outer.bbox.contains(inner.bbox)) continue;
//
////            // Exact PiP check
////            if (isPointInPolygon(test_pt, *outer.points)) {
//                enclosed_indices.push_back(inner.original_index);
//                break; // Found an enclosing contour; stop searching
////            }
//        }
//    }
//
//    return enclosed_indices;
//}
double CListContour:: EdgeWeight(CLineStrip* pLine, double R) 
{
	CLineStrip::iterator pos;
	int count = 0,index;
	double x,y;
	for(pos = pLine->begin(); pos!=pLine->end(); pos++) 
	{
		index = (*pos);
		x = GetXi(index); 
		y = GetYi(index);
		if (fabs(x) > R || fabs(y) > R) 
			count ++;
	}
	return (double)count/pLine->size();
}

bool::CListContour::OutputContour(char *fname) 
{
	std::ofstream file(fname);
	if (!file) 
	{ 
		// TRACE(_T("cannot open output file.\n")); 
		return false; 
	}

	file << std::setprecision(10);
	
	unsigned int i, index;
	CLineStrip* pStrip;
	CLineStrip::iterator pos2;
	CLineStripList::iterator pos;
	
	for(i=0;i<GetNPlanes();i++) {
		for(pos = m_vStripLists[i].begin();pos!=m_vStripLists[i].end();pos++) 
		{
			pStrip = (*pos);
			for(pos2 = pStrip->begin();pos2!=pStrip->end();pos2++) 
			{
				index = (*pos2);
				file << GetXi(index)<<"\t"<<GetYi(index)<<"\n";
			}
			file<<"\n";
		}
	}
	file.close();
	return true;
	
}

// remove intermediary points if colinear up to epsilon
    bool::CListContour::SimplifyContours(double epsilon) {
  int num = 0;
  int rej = 0;
  unsigned int i, index;
  CLineStrip* pStrip;
  CLineStripList::iterator pos1;

  for (i = 0; i < GetNPlanes(); i++) {
    for (pos1 = m_vStripLists[i].begin(); pos1 != m_vStripLists[i].end(); pos1++) {
      pStrip = (*pos1);
      CLineStrip::iterator pos2 = pStrip->begin(), pos3;
      double x0 = GetXi(*pos2);
      double y0 = GetYi(*pos2);
      pos2++;
      double x1 = GetXi(*pos2);
      double y1 = GetYi(*pos2);
      double pente = atan2(y1 - y0, x1 - x0);
      num += 2;
      while (pos2 != pStrip->end()) {
        pos3 = pos2;
        pos3++;
        num++;
        double x = GetXi(*pos3);
        double y = GetYi(*pos3);
        double currpente = atan2((y - y0), (x - x0));
        if (abs(currpente - pente) < epsilon) {
          rej++;
          x1 = x;
          y1 = y;
          pStrip->erase(pos2);
          pos2=pos3;
        }
        else {
          x0 = x1;
          x1 = x;
          y0 = y1;
          y1 = y;
          pente = atan2((y1 - y0), (x1 - x0));
        }
        pos2++;
      }
    }
  }
//      std::cerr<<"rejected: "<<rej<<" of "<<num<<" ( "<<(float)(rej)*100/(float)(num)<<"%)"<<std::endl; 
  return true;
}
    // should close contour CCW. Not used since 1) contours should be closed CW and 2 contour sampling in fill mode insures the contours are closed.
//
//struct Point {
//    double x;
//    double y;
//};
//
//struct Rect {
//    double xmin;
//    double ymin;
//    double xmax;
//    double ymax;
//
//    double width() const { return xmax - xmin; }
//    double height() const { return ymax - ymin; }
//    double perimeter() const { return 2.0 * (width() + height()); }
//};
//
//using Contour = std::vector<Point>;
//
//double wrapMod(double value, double period) {
//    double r = std::fmod(value, period);
//    return (r < 0.0) ? (r + period) : r;
//}
//
//double clampVal(double v, double lo, double hi) {
//    return std::max(lo, std::min(hi, v));
//}
//
//// Map a point lying on the rectangle boundary to CCW distance s in [0, P).
//double boundaryParam(const Point& p, const Rect& r, double eps) {
//    const double w = r.width();
//    const double h = r.height();
//    const double P = r.perimeter();
//
//    if (std::fabs(p.y - r.ymin) <= eps) {
//        return clampVal(p.x - r.xmin, 0.0, w);
//    }
//    if (std::fabs(p.x - r.xmax) <= eps) {
//        return w + clampVal(p.y - r.ymin, 0.0, h);
//    }
//    if (std::fabs(p.y - r.ymax) <= eps) {
//        return w + h + clampVal(r.xmax - p.x, 0.0, w);
//    }
//    if (std::fabs(p.x - r.xmin) <= eps) {
//        return wrapMod(2.0 * w + h + clampVal(r.ymax - p.y, 0.0, h), P);
//    }
//    throw std::invalid_argument("Contour endpoint does not lie on the rectangle boundary.");
//}
//
//// Append all rectangle corners strictly between sFrom and sTo going CCW.
//void appendCornersCCW(Contour& out,
//                      double sFrom,
//                      double sTo,
//                      const Rect& r,
//                      double eps) {
//    const double w = r.width();
//    const double h = r.height();
//    const double P = r.perimeter();
//    const double span = wrapMod(sTo - sFrom, P);
//
//    struct Corner {
//        double s;
//        Point pt;
//    };
//    const Corner corners[4] = {
//        {0.0,            {r.xmin, r.ymin}},
//        {w,              {r.xmax, r.ymin}},
//        {w + h,          {r.xmax, r.ymax}},
//        {2.0 * w + h,    {r.xmin, r.ymax}},
//    };
//
//    std::vector<Corner> crossed;
//    for (const auto& c : corners) {
//        double offset = wrapMod(sFrom - c.s, P);
//        if (offset > eps && offset < span - eps) {
//            crossed.push_back({offset, c.pt});
//        }
//    }
//    std::sort(crossed.begin(), crossed.end(),
//              [](const Corner& a, const Corner& b) { return a.s < b.s; });
//
//    for (const auto& c : crossed) {
//        out.push_back(c.pt);
//    }
//}
//
//bool isAlreadyClosed(const Contour& c, double eps) {
//    if (c.size() < 3) return false;
//    return std::hypot(c.front().x - c.back().x, c.front().y - c.back().y) <= eps;
//}
//
//// Closes open contours against `rect`. Already-closed loops pass through unchanged.
//// Flip `originCornerInside` to invert which side of the contours is filled along the border.
//std::vector<Contour> closeContoursOnRect(const std::vector<Contour>& contours,
//                                         const Rect& rect,
//                                         bool originCornerInside = true,
//                                         double eps = 1e-6) {
//    std::vector<Contour> result;
//    std::vector<Contour> open;
//
//    for (const auto& c : contours) {
//        if (c.size() < 2) continue;
//        if (isAlreadyClosed(c, eps)) {
//            result.push_back(c);
//        } else {
//            open.push_back(c);
//        }
//    }
//    if (open.empty()) return result;
//
//    struct EndpointEvent {
//        double s;
//        std::size_t contourIdx;
//        bool isBack;
//    };
//
//    std::vector<EndpointEvent> events;
//    events.reserve(open.size() * 2);
//    for (std::size_t i = 0; i < open.size(); ++i) {
////      std::cerr<<open[i].front().x<<","<<open[i].front().y<<" -- ";
////      std::cerr<<open[i].back().x<<","<<open[i].back().y<<std::endl;
//        events.push_back({boundaryParam(open[i].front(), rect, eps), i, false});
//        events.push_back({boundaryParam(open[i].back(), rect, eps), i, true});
//    }
//
//    std::sort(events.begin(), events.end(),
//              [](const EndpointEvent& a, const EndpointEvent& b) { return a.s < b.s; });
//
//    const std::size_t m = events.size();
//    // Lookup table from (contourIdx, isBack) -> sorted event index.
//    std::vector<std::size_t> eventOf(open.size() * 2, 0);
//    for (std::size_t ev = 0; ev < m; ++ev) {
//        const auto& e = events[ev];
//        eventOf[e.contourIdx * 2 + (e.isBack ? 1 : 0)] = ev;
//    }
//
//    // Build symmetric boundary pairing:
//    // If originCornerInside is true, s = 0 lies inside segment (m - 1, 0).
//    // Otherwise, s = 0 lies outside and pairs are (0, 1), (2, 3), ...
//    std::vector<std::size_t> pairOf(m, 0);
//    const std::size_t shift = originCornerInside ? (m - 1) : 0;
//    for (std::size_t k = 0; k < m; k += 2) {
//        std::size_t a = (shift + k) % m;
//        std::size_t b = (shift + k + 1) % m;
//        pairOf[a] = b;
//        pairOf[b] = a;
//    }
//
//    std::vector<bool> visited(open.size(), false);
//    for (std::size_t startEv = 0; startEv < m; ++startEv) {
//        if (visited[events[startEv].contourIdx]) continue;
//
//        Contour poly;
//        std::size_t ev = startEv;
//        while (!visited[events[ev].contourIdx]) {
//            const auto& enter = events[ev];
//            visited[enter.contourIdx] = true;
//
//            const Contour& src = open[enter.contourIdx];
//            if (enter.isBack) {
//                poly.insert(poly.end(), src.rbegin(), src.rend());
//            } else {
//                poly.insert(poly.end(), src.begin(), src.end());
//            }
//
//            std::size_t exitEv = eventOf[enter.contourIdx * 2 + (enter.isBack ? 0 : 1)];
//            std::size_t nextEv = pairOf[exitEv];
//
//            // Walk CCW from exitEv to nextEv when nextEv is the forward neighbor;
//            // otherwise walk CW by collecting corners CCW from nextEv to exitEv in reverse.
//            if (nextEv == (exitEv + 1) % m) {
//                appendCornersCCW(poly, events[exitEv].s, events[nextEv].s, rect, eps);
//            } else {
//                Contour revCorners;
//                appendCornersCCW(revCorners, events[nextEv].s, events[exitEv].s, rect, eps);
//                poly.insert(poly.end(), revCorners.rbegin(), revCorners.rend());
//            }
//            ev = nextEv;
//        }
//        result.push_back(std::move(poly));
//    }
//
//    return result;
//}
//bool::CListContour::PlotClosedContour(const unsigned int iPlane, void (plotfunc)(int, const double**, const double**, const int*)){
//  unsigned int index;
//  CLineStrip* pStrip;
//  CLineStrip::iterator pos2,ref2;
//  CLineStripList::iterator pos;
//  if (iPlane < 0 || iPlane > GetNPlanes() - 1) return true; //silently
////  std::cerr<<m_pLimits[0]<<" "<<m_pLimits[2]<<" "<<m_pLimits[1]<<" "<<m_pLimits[3]<<std::endl;
//  Rect bounds{m_pLimits[0],m_pLimits[2],m_pLimits[1],m_pLimits[3] };
//  std::vector<Contour> open;
//   for (pos = m_vStripLists[iPlane].begin(); pos != m_vStripLists[iPlane].end(); pos++) {
//    pStrip = (*pos);
//    std::vector<Point> points;
//    for (pos2 = pStrip->begin(); pos2 != pStrip->end(); pos2++) {
//      double x, y;
//      index = (*pos2);
//      x = GetXi(index);
//      y= GetYi(index);
//      GetWorldXYi(x,y);
//      Point p={GetXi(index),GetYi(index)};
//      points.push_back(p);
//    }
//    open.push_back(points);
//  }
//  auto closed = closeContoursOnRect(open, bounds, /*originCornerInside=*/false);
//  
//  int npoly=closed.size();
//  if (npoly == 0) return true; //silently
// 
//  double** x=(double**)malloc(npoly*sizeof(double*));
//  double** y=(double**)malloc(npoly*sizeof(double*));
//  int *npoi=(int*)malloc(npoly*sizeof(int*));
//  
//  for (std::size_t ipol = 0; ipol < closed.size(); ++ipol) {
//    npoi[ipol]=closed[ipol].size();
//    if (npoi[ipol]<2) continue;
//    x[ipol]=(double*)malloc(npoi[ipol]*sizeof(double*));
//    y[ipol]=(double*)malloc(npoi[ipol]*sizeof(double*));
//    int k=0;
//       for (const auto& p : closed[ipol]) {
//             x[ipol][k]=p.x;
//             y[ipol][k]=p.y ;
//             k++;
//        }
//  }
//  plotfunc(npoly,(const double**)x,(const double**)y,(const int*)npoi);
//  for (int i=0; i< npoly; ++i) {
//  free(y[i]);
//  free(x[i]);
//  }
//  free(x);
//  free(y);
//  free(npoi);
//
//  return true;
//}
bool::CListContour::PlotContour(bool doFill, const unsigned int iPlane, void (plotfunc)(int, const double**, const double**, const int*, bool complexPath)) {
  int nminPoin=(doFill)?3:2;
  unsigned int index;
  CLineStrip* pStrip;
  CLineStrip::iterator pos2,ref2;
  CLineStripList::iterator pos;
  if (iPlane < 0 || iPlane > GetNPlanes() - 1) return true; //silently
  int npoly=0;
  for (pos = m_vStripLists[iPlane].begin(); pos != m_vStripLists[iPlane].end(); pos++) {
    pStrip = (*pos);
    int npoi=pStrip->size();
    if (npoi<nminPoin) continue;
    npoly++;
  }
  if (npoly == 0) return true; //silently
  
  // will trace contour complexity
  std::vector<ContourInfo> items;
  items.reserve(npoly);

  double** x=(double**)malloc(npoly*sizeof(double*));
  double** y=(double**)malloc(npoly*sizeof(double*));
  int *npoi=(int*)malloc(npoly*sizeof(int*));
  int ipol=0;
  for (pos = m_vStripLists[iPlane].begin(); pos != m_vStripLists[iPlane].end(); pos++) {
    pStrip = (*pos);
    npoi[ipol]=pStrip->size();
    if (npoi[ipol]<nminPoin) continue;
    x[ipol]=(double*)malloc(npoi[ipol]*sizeof(double*));
    y[ipol]=(double*)malloc(npoi[ipol]*sizeof(double*));
    index = (*pStrip->begin());
    double xx,yy,xx0,yy0;
    xx0 =  GetXi(index);
    yy0 =  GetYi(index);
    x[ipol][0] = xx0;
    y[ipol][0] = yy0;
    GetWorldXYi(x[ipol][0],y[ipol][0]);
    BBox box{xx0, yy0, xx0, yy0};
    double area = 0.0;
    int k=1;
    for (pos2 = ++pStrip->begin(); pos2 != pStrip->end(); pos2++, k++) {
      index = (*pos2);
      xx=GetXi(index);
      yy=GetYi(index);
      x[ipol][k] = xx;
      y[ipol][k] = yy;
      GetWorldXYi(x[ipol][k],y[ipol][k]);
      box.min_x = std::min(box.min_x, xx0);
      box.min_y = std::min(box.min_y, yy0);
      box.max_x = std::max(box.max_x, xx0);
      box.max_y = std::max(box.max_y, yy0);
      area += (xx + xx0) * (yy - yy0);
      yy0=yy;
      xx0=xx;
    }
    box.min_x = std::min(box.min_x, xx0);
    box.min_y = std::min(box.min_y, yy0);
    box.max_x = std::max(box.max_x, xx0);
    box.max_y = std::max(box.max_y, yy0);
    area += (xx + xx0) * (yy - yy0);
//    std::cerr<<"contour "<<ipol<<", value= "<<GetPlane(iPlane)<<", area; "<<std::abs(area * 0.5)<<std::endl;
    if (std::abs(area) < 1e-6) {npoly--;continue;} // remove null-sized contour (would crash)
    items.push_back({ipol, box, std::abs(area * 0.5)});
    ipol++;
  }
  if (npoly==0) return true; //silently (will lose some memory)
    // 2. Sort descending by area
    std::sort(items.begin(), items.end(), [](const ContourInfo& a, const ContourInfo& b) {
        return a.area > b.area;
    });

    std::vector<size_t> enclosed_indices;

    // 3. Test each contour against strictly larger contours
    for (size_t i = 1; i < items.size(); ++i) {
        const auto& inner = items[i];
        //Point test_pt = (*inner.points)[0];

        // Iterate backwards (from closest larger area up to largest)
        // Checking closest larger areas first hits the immediate parent fastest
        for (size_t j = i; j-- > 0; ) {
            const auto& outer = items[j];
            
            // Fast AABB rejection
            if (!outer.bbox.contains(inner.bbox)) continue;

//            // Exact PiP check
//            if (isPointInPolygon(test_pt, *outer.points)) {
                enclosed_indices.push_back(inner.original_index);
                break; // Found an enclosing contour; stop searching
//            }
        }
    }
    // pass a hint of path complexity to plotfunc
  plotfunc(npoly,(const double**)x,(const double**)y,(const int*)npoi, enclosed_indices.size()>0);
  for (int i=0; i< npoly; ++i) {
  free(y[i]);
  free(x[i]);
  }
  free(x);
  free(y);
  free(npoi);

  return true;

}
