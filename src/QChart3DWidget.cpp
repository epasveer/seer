// SPDX-FileCopyrightText: 2021 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#include "QChart3DWidget.h"
#include <QtWidgets/QToolTip>
#include <QtGui/QPainter>
#include <QtGui/QFontMetricsF>
#include <QtGui/QPolygonF>
#include <QtGui/QImage>
#include <QtGui/QMouseEvent>
#include <QtGui/QWheelEvent>
#include <QtGui/QKeyEvent>
#include <QtPrintSupport/QPrinter>
#include <QtPrintSupport/QPrintDialog>
#include <QtCore/QDebug>
#include <algorithm>
#include <cmath>
#include <limits>
#include <vector>

namespace {

    const double kDefaultAzimuth   = -60.0;
    const double kDefaultElevation =  30.0;
    const double kPi               = 3.14159265358979323846;

    // Faces/points above these counts are drawn without antialiasing and
    // without decorations while the view is being dragged.
    const int    kFastFaceCount    = 4000;
    const int    kFastPointCount   = 20000;

    //
    // Color map control points, evenly spaced over [0,1].
    //
    struct RGB { unsigned char r, g, b; };

    const RGB kViridis[] = {
        { 68,   1,  84}, { 72,  40, 120}, { 62,  73, 137}, { 49, 104, 142}, { 38, 130, 142},
        { 31, 158, 137}, { 53, 183, 121}, {109, 205,  89}, {180, 222,  44}, {253, 231,  37}
    };

    const RGB kPlasma[] = {
        { 13,   8, 135}, { 71,   3, 159}, {114,   1, 168}, {156,  23, 158}, {189,  55, 134},
        {216,  87, 107}, {237, 121,  83}, {251, 159,  58}, {253, 202,  38}, {240, 249,  33}
    };

    const RGB kJet[] = {
        {  0,   0, 143}, {  0,   0, 255}, {  0, 127, 255}, {  0, 255, 255}, {127, 255, 127},
        {255, 255,   0}, {255, 127,   0}, {255,   0,   0}, {127,   0,   0}
    };

    const RGB kCoolWarm[] = {
        { 59,  76, 192}, { 98, 130, 234}, {141, 176, 254}, {184, 208, 249}, {221, 221, 221},
        {245, 196, 173}, {244, 154, 123}, {222,  96,  77}, {180,   4,  38}
    };

    const RGB kGrayscale[] = {
        { 20,  20,  20}, {235, 235, 235}
    };

    QColor interpolate (const RGB* table, int count, double t) {

        if (std::isfinite(t) == false) {
            t = 0.0;
        }

        t = std::min(1.0, std::max(0.0, t));

        double pos  = t * (count - 1);
        int    i    = std::min(count - 2, (int)std::floor(pos));
        double f    = pos - i;

        const RGB& a = table[i];
        const RGB& b = table[i+1];

        return QColor((int)std::lround(a.r + (b.r - a.r) * f),
                      (int)std::lround(a.g + (b.g - a.g) * f),
                      (int)std::lround(a.b + (b.b - a.b) * f));
    }

    double niceNumber (double range, bool round) {

        if (range <= 0.0 || std::isfinite(range) == false) {
            return 1.0;
        }

        double exponent = std::floor(std::log10(range));
        double fraction = range / std::pow(10.0, exponent);
        double nice;

        if (round) {
            if      (fraction < 1.5) nice = 1.0;
            else if (fraction < 3.0) nice = 2.0;
            else if (fraction < 7.0) nice = 5.0;
            else                     nice = 10.0;
        }else{
            if      (fraction <= 1.0) nice = 1.0;
            else if (fraction <= 2.0) nice = 2.0;
            else if (fraction <= 5.0) nice = 5.0;
            else                      nice = 10.0;
        }

        return nice * std::pow(10.0, exponent);
    }

    QVector<double> niceTicks (double lo, double hi, int target) {

        QVector<double> ticks;

        if (hi <= lo || std::isfinite(lo) == false || std::isfinite(hi) == false) {
            return ticks;
        }

        double range = niceNumber(hi - lo, false);
        double step  = niceNumber(range / std::max(1, target - 1), true);
        double start = std::ceil(lo / step) * step;

        for (double v = start; v <= hi + step * 1e-9; v += step) {

            double tick = std::fabs(v) < step * 1e-9 ? 0.0 : v;

            ticks.push_back(tick);

            if (ticks.size() > 50) {
                break;
            }
        }

        return ticks;
    }

    QString tickText (double v) {
        return QString::number(v, 'g', 6);
    }

    QPointF unitDirection (const QPointF& from, const QPointF& to, const QPointF& fallback) {

        QPointF d   = to - from;
        double  len = std::sqrt(d.x()*d.x() + d.y()*d.y());

        if (len < 1e-6) {
            return fallback;
        }

        return d / len;
    }

    // Draw text centered at a point.
    void drawCenteredText (QPainter& painter, const QPointF& pos, const QString& text) {

        QFontMetricsF fm(painter.font());
        QRectF        r(0, 0, fm.horizontalAdvance(text) + 2, fm.height());

        r.moveCenter(pos);

        painter.drawText(r, Qt::AlignCenter, text);
    }
}

//
// Projection
//

QPointF QChart3DWidget::Projection::map (double x, double y, double z) const {

    if (flatten) {
        z = floorZ;
    }

    double xr =  x * cosA - y * sinA;
    double yr =  x * sinA + y * cosA;
    double up =  z * cosE + yr * sinE;

    return QPointF(center.x() + scale * xr, center.y() - scale * up);
}

double QChart3DWidget::Projection::depth (double x, double y, double z) const {

    if (flatten) {
        z = floorZ;
    }

    double yr = x * sinA + y * cosA;

    return -yr * cosE + z * sinE;
}

//
// QChart3DWidget
//

QChart3DWidget::QChart3DWidget (QWidget* parent) : QWidget(parent) {

    _chartStyle     = SurfaceStyle;
    _dataLayout     = AutoLayout;
    _gridOrder      = YMajorOrder;
    _contourMode    = NoContours;
    _contourLevels  = 10;
    _dropLines      = false;
    _projections    = false;
    _colorScale     = true;
    _colorMap       = ViridisColorMap;
    _darkTheme      = false;

    _azimuth        = kDefaultAzimuth;
    _elevation      = kDefaultElevation;
    _zoom           = 1.0;
    _pan            = QPointF(0, 0);
    _dragging       = false;
    _panning        = false;

    _isGrid         = false;

    for (int a=0; a<3; a++) {
        _min[a] = 0.0;
        _max[a] = 1.0;
    }

    _labels[0] = "X";
    _labels[1] = "Y";
    _labels[2] = "Z";

    setFocusPolicy(Qt::StrongFocus);
    setMouseTracking(true);
    setAttribute(Qt::WA_OpaquePaintEvent);

    rebuild();
}

QChart3DWidget::~QChart3DWidget () {
}

QSize QChart3DWidget::sizeHint () const {
    return QSize(600, 450);
}

QSize QChart3DWidget::minimumSizeHint () const {
    return QSize(200, 150);
}

void QChart3DWidget::setData (const QVector<double>& x, const QVector<double>& y, const QVector<double>& z) {

    _x = x;
    _y = y;
    _z = z;

    rebuild();
    update();
}

void QChart3DWidget::setAxisLabels (const QString& x, const QString& y, const QString& z) {

    _labels[0] = x;
    _labels[1] = y;
    _labels[2] = z;

    update();
}

void QChart3DWidget::setChartStyle (ChartStyle style) {

    _chartStyle = style;

    update();
}

QChart3DWidget::ChartStyle QChart3DWidget::chartStyle () const {
    return _chartStyle;
}

void QChart3DWidget::setDataLayout (DataLayout layout) {

    _dataLayout = layout;

    rebuild();
    update();
}

QChart3DWidget::DataLayout QChart3DWidget::dataLayout () const {
    return _dataLayout;
}

void QChart3DWidget::setGridOrder (GridOrder order) {

    _gridOrder = order;

    rebuild();
    update();
}

QChart3DWidget::GridOrder QChart3DWidget::gridOrder () const {
    return _gridOrder;
}

void QChart3DWidget::setContourMode (ContourMode mode) {

    _contourMode = mode;

    update();
}

QChart3DWidget::ContourMode QChart3DWidget::contourMode () const {
    return _contourMode;
}

void QChart3DWidget::setContourLevels (int levels) {

    _contourLevels = std::max(1, std::min(100, levels));

    buildContours();
    update();
}

int QChart3DWidget::contourLevels () const {
    return _contourLevels;
}

void QChart3DWidget::setDropLines (bool flag) {

    _dropLines = flag;

    update();
}

bool QChart3DWidget::dropLines () const {
    return _dropLines;
}

void QChart3DWidget::setProjections (bool flag) {

    _projections = flag;

    update();
}

bool QChart3DWidget::projections () const {
    return _projections;
}

void QChart3DWidget::setColorScale (bool flag) {

    _colorScale = flag;

    update();
}

bool QChart3DWidget::colorScale () const {
    return _colorScale;
}

void QChart3DWidget::setColorMap (ColorMap map) {

    _colorMap = map;

    update();
}

QChart3DWidget::ColorMap QChart3DWidget::colorMap () const {
    return _colorMap;
}

void QChart3DWidget::setTitle (const QString& title) {

    _title = title;

    update();
}

const QString& QChart3DWidget::title () const {
    return _title;
}

void QChart3DWidget::setDarkTheme (bool flag) {

    _darkTheme = flag;

    update();
}

bool QChart3DWidget::darkTheme () const {
    return _darkTheme;
}

void QChart3DWidget::setViewPreset (ViewPreset preset) {

    switch (preset) {
        case IsometricView: _azimuth = kDefaultAzimuth; _elevation = kDefaultElevation; break;
        case TopView:       _azimuth =   0.0;           _elevation = 90.0;              break;
        case FrontView:     _azimuth =   0.0;           _elevation =  0.0;              break;
        case SideView:      _azimuth = -90.0;           _elevation =  0.0;              break;
    }

    _zoom = 1.0;
    _pan  = QPointF(0, 0);

    update();
}

void QChart3DWidget::resetView () {

    setViewPreset(IsometricView);
}

const QString& QChart3DWidget::layoutDescription () const {
    return _description;
}

QColor QChart3DWidget::mapColor (double t) const {

    switch (_colorMap) {
        case ViridisColorMap:   return interpolate(kViridis,   sizeof(kViridis)/sizeof(RGB),   t);
        case PlasmaColorMap:    return interpolate(kPlasma,    sizeof(kPlasma)/sizeof(RGB),    t);
        case JetColorMap:       return interpolate(kJet,       sizeof(kJet)/sizeof(RGB),       t);
        case CoolWarmColorMap:  return interpolate(kCoolWarm,  sizeof(kCoolWarm)/sizeof(RGB),  t);
        case GrayscaleColorMap: return interpolate(kGrayscale, sizeof(kGrayscale)/sizeof(RGB), t);
    }

    return interpolate(kViridis, sizeof(kViridis)/sizeof(RGB), t);
}

double QChart3DWidget::normalize (int axis, double value) const {

    double mid  = (_max[axis] + _min[axis]) * 0.5;
    double half = (_max[axis] - _min[axis]) * 0.5;

    return (value - mid) / half;
}

//
// Build the vertices, faces, and polylines from the X/Y/Z arrays.
//
void QChart3DWidget::rebuild () {

    _vertices.clear();
    _faces.clear();
    _polylines.clear();
    _segments.clear();
    _faceSegments.clear();
    _screenPoints.clear();
    _message     = "";
    _description = "";
    _isGrid      = false;

    int nx = _x.size();
    int ny = _y.size();
    int nz = _z.size();

    if (nz == 0) {
        _message     = "Define the Z array (and X and Y) to plot.";
        _description = "No data.";
        emit layoutChanged(_description);
        return;
    }

    // Decide the layout.
    bool gridFits = nx >= 2 && ny >= 2 && (qint64)nx * (qint64)ny == (qint64)nz;

    if (_dataLayout == AutoLayout) {
        _isGrid = gridFits;

    }else if (_dataLayout == GridLayout) {

        if (gridFits == false) {
            _message     = QString("Grid layout needs Z to have X×Y elements (%1×%2 = %3). Z has %4.").arg(nx).arg(ny).arg((qint64)nx*ny).arg(nz);
            _description = "Grid: size mismatch.";
            emit layoutChanged(_description);
            return;
        }

        _isGrid = true;

    }else{
        _isGrid = false;
    }

    auto makeVertex = [](double x, double y, double z, int index) {
        Vertex v;
        v.x = x; v.y = y; v.z = z;
        v.nx = 0; v.ny = 0; v.nz = 0;
        v.index = index;
        v.valid = std::isfinite(x) && std::isfinite(y) && std::isfinite(z);
        return v;
    };

    if (_isGrid) {

        _vertices.reserve(nx * ny);

        for (int j=0; j<ny; j++) {
            for (int i=0; i<nx; i++) {

                int zi = (_gridOrder == YMajorOrder) ? (j * nx + i) : (i * ny + j);

                _vertices.push_back(makeVertex(_x[i], _y[j], _z[zi], zi));
            }
        }

        // One quad per grid cell.
        _faces.reserve((nx-1) * (ny-1));

        for (int j=0; j<ny-1; j++) {
            for (int i=0; i<nx-1; i++) {

                Face f;
                f.v[0]  = j * nx + i;
                f.v[1]  = j * nx + i + 1;
                f.v[2]  = (j+1) * nx + i + 1;
                f.v[3]  = (j+1) * nx + i;
                f.count = 4;
                f.t     = 0;
                f.shade = 1;

                _faces.push_back(f);
            }
        }

        // One polyline per Y row (a waterfall plot in Line style).
        for (int j=0; j<ny; j++) {

            QVector<int> line;

            for (int i=0; i<nx; i++) {
                line.push_back(j * nx + i);
            }

            _polylines.push_back(line);
        }

        _description = QString("Grid: %1 × %2 (X × Y), Z %3").arg(nx).arg(ny).arg(_gridOrder == YMajorOrder ? "[y][x]" : "[x][y]");

    }else{

        // Scattered. Missing X or Y use the element index.
        int n = nz;

        if (nx > 0) n = std::min(n, nx);
        if (ny > 0) n = std::min(n, ny);

        _vertices.reserve(n);

        QVector<int> line;

        for (int k=0; k<n; k++) {

            _vertices.push_back(makeVertex(nx > 0 ? _x[k] : k, ny > 0 ? _y[k] : k, _z[k], k));

            line.push_back(k);
        }

        _polylines.push_back(line);

        _description = QString("Scattered: %1 points").arg(n);

        if ((nx > 0 && nx != nz) || (ny > 0 && ny != nz)) {
            _description += QString(" (arrays truncated to %1)").arg(n);
        }

        if (nx == 0 || ny == 0) {
            _description += QString(" (%1 uses the index)").arg(nx == 0 && ny == 0 ? "X and Y" : (nx == 0 ? "X" : "Y"));
        }
    }

    // Data ranges.
    for (int a=0; a<3; a++) {
        _min[a] =  std::numeric_limits<double>::max();
        _max[a] = -std::numeric_limits<double>::max();
    }

    int validCount = 0;

    for (const Vertex& v : _vertices) {

        if (v.valid == false) {
            continue;
        }

        double vals[3] = { v.x, v.y, v.z };

        for (int a=0; a<3; a++) {
            _min[a] = std::min(_min[a], vals[a]);
            _max[a] = std::max(_max[a], vals[a]);
        }

        validCount++;
    }

    if (validCount == 0) {
        _message = "No finite values to plot.";
        _faces.clear();
        _polylines.clear();
        emit layoutChanged(_description);
        return;
    }

    // Give flat axes some extent.
    for (int a=0; a<3; a++) {

        if (_max[a] - _min[a] <= std::fabs(_max[a]) * 1e-12) {

            double pad = _max[a] == 0.0 ? 0.5 : std::fabs(_max[a]) * 0.1;

            _min[a] -= pad;
            _max[a] += pad;
        }
    }

    // Normalize into the unit box.
    for (Vertex& v : _vertices) {

        if (v.valid == false) {
            continue;
        }

        v.nx = normalize(0, v.x);
        v.ny = normalize(1, v.y);
        v.nz = normalize(2, v.z);
    }

    if (_isGrid == false) {

        triangulate();

        _description += QString(", %1 triangles").arg(_faces.size());

        if (_faces.isEmpty() && _vertices.size() >= 3) {
            _description += " (points are collinear, no surface)";
        }
    }

    // Drop faces with invalid vertices. Compute color and lighting.
    const double lx = -0.40, ly = -0.55, lz = 0.73; // Fixed light direction (unit length).

    QVector<Face> faces;
    faces.reserve(_faces.size());

    for (Face f : _faces) {

        bool   ok = true;
        double zs = 0.0;

        for (int k=0; k<f.count; k++) {

            const Vertex& v = _vertices[f.v[k]];

            if (v.valid == false) {
                ok = false;
                break;
            }

            zs += v.nz;
        }

        if (ok == false) {
            continue;
        }

        f.t = (zs / f.count + 1.0) * 0.5;

        // Normal from the diagonals (works for triangles and quads).
        const Vertex& a = _vertices[f.v[0]];
        const Vertex& b = _vertices[f.v[1]];
        const Vertex& c = _vertices[f.v[2]];
        const Vertex& d = _vertices[f.v[f.count == 4 ? 3 : 0]];

        double ux = c.nx - a.nx, uy = c.ny - a.ny, uz = c.nz - a.nz;
        double wx = (f.count == 4 ? d.nx - b.nx : b.nx - a.nx);
        double wy = (f.count == 4 ? d.ny - b.ny : b.ny - a.ny);
        double wz = (f.count == 4 ? d.nz - b.nz : b.nz - a.nz);

        double cx = uy * wz - uz * wy;
        double cy = uz * wx - ux * wz;
        double cz = ux * wy - uy * wx;
        double len = std::sqrt(cx*cx + cy*cy + cz*cz);

        if (len > 0.0) {
            f.shade = 0.45 + 0.55 * std::fabs((cx * lx + cy * ly + cz * lz) / len);
        }else{
            f.shade = 1.0;
        }

        faces.push_back(f);
    }

    _faces = faces;

    buildContours();

    emit layoutChanged(_description);
}

//
// Delaunay triangulation of the (normalized) x,y points of the vertices.
// Bowyer-Watson with an x-sorted sweep: triangles whose circumcircle lies
// entirely to the left of the current point can never be invalidated again
// and are retired, which keeps the working set small.
//
void QChart3DWidget::triangulate () {

    struct Point    { double x, y; int vertex; };
    struct Triangle { int a, b, c; double cx, cy, r2; };
    struct Edge     { int a, b; };

    QVector<Point> pts;
    pts.reserve(_vertices.size() + 3);

    for (int i=0; i<_vertices.size(); i++) {
        if (_vertices[i].valid) {
            pts.push_back(Point{_vertices[i].nx, _vertices[i].ny, i});
        }
    }

    std::sort(pts.begin(), pts.end(), [](const Point& p, const Point& q) {
        return p.x < q.x || (p.x == q.x && p.y < q.y);
    });

    // Remove duplicate points.
    QVector<Point> unique;
    unique.reserve(pts.size() + 3);

    for (const Point& p : pts) {
        if (unique.isEmpty() || std::fabs(unique.back().x - p.x) > 1e-12 || std::fabs(unique.back().y - p.y) > 1e-12) {
            unique.push_back(p);
        }
    }

    pts = unique;

    int n = pts.size();

    if (n < 3) {
        return;
    }

    // Super triangle containing [-1,1]^2.
    pts.push_back(Point{-20.0, -20.0, -1});
    pts.push_back(Point{ 20.0, -20.0, -1});
    pts.push_back(Point{  0.0,  40.0, -1});

    auto makeTriangle = [&pts](int a, int b, int c) {

        Triangle t;
        t.a = a; t.b = b; t.c = c;

        double ax = pts[a].x, ay = pts[a].y;
        double bx = pts[b].x, by = pts[b].y;
        double cx = pts[c].x, cy = pts[c].y;

        double d = 2.0 * (ax * (by - cy) + bx * (cy - ay) + cx * (ay - by));

        if (std::fabs(d) < 1e-18) {
            // Degenerate. Make it 'bad' for every later point so it gets replaced.
            t.cx = std::numeric_limits<double>::max();
            t.cy = 0.0;
            t.r2 = std::numeric_limits<double>::max();
            return t;
        }

        double a2 = ax*ax + ay*ay;
        double b2 = bx*bx + by*by;
        double c2 = cx*cx + cy*cy;

        t.cx = (a2 * (by - cy) + b2 * (cy - ay) + c2 * (ay - by)) / d;
        t.cy = (a2 * (cx - bx) + b2 * (ax - cx) + c2 * (bx - ax)) / d;
        t.r2 = (ax - t.cx) * (ax - t.cx) + (ay - t.cy) * (ay - t.cy);

        return t;
    };

    std::vector<Triangle> open;
    std::vector<Triangle> closed;
    std::vector<Edge>     edges;

    open.push_back(makeTriangle(n, n+1, n+2));

    for (int i=0; i<n; i++) {

        const Point& p = pts[i];

        edges.clear();

        for (size_t k=0; k<open.size(); ) {

            const Triangle& t = open[k];

            if (t.r2 == std::numeric_limits<double>::max()) {
                // Degenerate: always replace.
                edges.push_back(Edge{t.a, t.b});
                edges.push_back(Edge{t.b, t.c});
                edges.push_back(Edge{t.c, t.a});
                open[k] = open.back();
                open.pop_back();
                continue;
            }

            double dx = p.x - t.cx;

            if (dx > 0.0 && dx * dx > t.r2) {
                closed.push_back(t);
                open[k] = open.back();
                open.pop_back();
                continue;
            }

            double dy = p.y - t.cy;

            if (dx * dx + dy * dy < t.r2) {
                edges.push_back(Edge{t.a, t.b});
                edges.push_back(Edge{t.b, t.c});
                edges.push_back(Edge{t.c, t.a});
                open[k] = open.back();
                open.pop_back();
                continue;
            }

            k++;
        }

        // Keep only the boundary edges of the hole (edges seen once).
        for (Edge& e : edges) {
            if (e.a > e.b) {
                std::swap(e.a, e.b);
            }
        }

        std::sort(edges.begin(), edges.end(), [](const Edge& e, const Edge& f) {
            return e.a < f.a || (e.a == f.a && e.b < f.b);
        });

        for (size_t k=0; k<edges.size(); ) {

            if (k + 1 < edges.size() && edges[k].a == edges[k+1].a && edges[k].b == edges[k+1].b) {

                size_t j = k;
                while (j < edges.size() && edges[j].a == edges[k].a && edges[j].b == edges[k].b) {
                    j++;
                }
                k = j;
                continue;
            }

            open.push_back(makeTriangle(edges[k].a, edges[k].b, i));
            k++;
        }
    }

    closed.insert(closed.end(), open.begin(), open.end());

    _faces.reserve((int)closed.size());

    for (const Triangle& t : closed) {

        if (t.a >= n || t.b >= n || t.c >= n) {
            continue;
        }

        // Skip slivers with no area.
        double area = (pts[t.b].x - pts[t.a].x) * (pts[t.c].y - pts[t.a].y) - (pts[t.c].x - pts[t.a].x) * (pts[t.b].y - pts[t.a].y);

        if (std::fabs(area) < 1e-14) {
            continue;
        }

        Face f;
        f.v[0]  = pts[t.a].vertex;
        f.v[1]  = pts[t.b].vertex;
        f.v[2]  = pts[t.c].vertex;
        f.v[3]  = -1;
        f.count = 3;
        f.t     = 0;
        f.shade = 1;

        _faces.push_back(f);
    }
}

//
// Contour segments at evenly spaced Z levels, per face.
//
void QChart3DWidget::buildContours () {

    _segments.clear();
    _faceSegments.clear();

    if (_faces.isEmpty()) {
        return;
    }

    _faceSegments.resize(_faces.size());

    QVector<double> levels;

    for (int k=1; k<=_contourLevels; k++) {
        levels.push_back(-1.0 + 2.0 * k / (_contourLevels + 1));
    }

    for (int fi=0; fi<_faces.size(); fi++) {

        const Face& f = _faces[fi];

        // Quads are split into two triangles.
        int tris[2][3] = { {f.v[0], f.v[1], f.v[2]}, {f.v[0], f.v[2], f.count == 4 ? f.v[3] : -1} };
        int ntris      = f.count == 4 ? 2 : 1;

        for (int ti=0; ti<ntris; ti++) {

            const Vertex* v[3] = { &_vertices[tris[ti][0]], &_vertices[tris[ti][1]], &_vertices[tris[ti][2]] };

            double zmin = std::min(v[0]->nz, std::min(v[1]->nz, v[2]->nz));
            double zmax = std::max(v[0]->nz, std::max(v[1]->nz, v[2]->nz));

            for (double level : levels) {

                if (level < zmin || level > zmax || zmin == zmax) {
                    continue;
                }

                double pts[2][3];
                int    count = 0;

                for (int e=0; e<3 && count<2; e++) {

                    const Vertex* p = v[e];
                    const Vertex* q = v[(e+1)%3];

                    bool pa = p->nz >= level;
                    bool qa = q->nz >= level;

                    if (pa == qa) {
                        continue;
                    }

                    double s = (level - p->nz) / (q->nz - p->nz);

                    pts[count][0] = p->nx + s * (q->nx - p->nx);
                    pts[count][1] = p->ny + s * (q->ny - p->ny);
                    pts[count][2] = level;
                    count++;
                }

                if (count == 2) {

                    Segment seg;

                    for (int c=0; c<3; c++) {
                        seg.a[c] = pts[0][c];
                        seg.b[c] = pts[1][c];
                    }

                    seg.t = (level + 1.0) * 0.5;

                    _faceSegments[fi].push_back(_segments.size());
                    _segments.push_back(seg);
                }
            }
        }
    }
}

//
// Painting.
//

void QChart3DWidget::paintEvent (QPaintEvent* event) {

    Q_UNUSED(event);

    QPainter painter(this);

    bool fast = _dragging && (_faces.size() > kFastFaceCount || _vertices.size() > kFastPointCount);

    drawChart(painter, QRectF(rect()), _darkTheme, fast);
}

void QChart3DWidget::drawMessage (QPainter& painter, const QRectF& rect, const QString& text, const QColor& color) {

    painter.setPen(color);
    painter.drawText(rect, Qt::AlignCenter | Qt::TextWordWrap, text);
}

void QChart3DWidget::drawColorScale (QPainter& painter, const QRectF& rect, const QColor& fg) {

    // Gradient.
    const int steps = 64;

    painter.setPen(Qt::NoPen);

    for (int s=0; s<steps; s++) {

        double  t0 = (double)s / steps;
        double  t1 = (double)(s + 1) / steps;
        QRectF  band(rect.left(), rect.bottom() - t1 * rect.height(), rect.width(), (t1 - t0) * rect.height() + 0.5);

        painter.setBrush(mapColor((t0 + t1) * 0.5));
        painter.drawRect(band);
    }

    painter.setBrush(Qt::NoBrush);
    painter.setPen(QPen(fg, 1));
    painter.drawRect(rect);

    // Ticks.
    QFontMetricsF   fm(painter.font());
    QVector<double> ticks = niceTicks(_min[2], _max[2], 6);

    for (double v : ticks) {

        double t = (v - _min[2]) / (_max[2] - _min[2]);
        double y = rect.bottom() - t * rect.height();

        painter.drawLine(QPointF(rect.right(), y), QPointF(rect.right() + 4, y));
        painter.drawText(QPointF(rect.right() + 7, y + fm.ascent() * 0.5 - 1), tickText(v));
    }

    drawCenteredText(painter, QPointF(rect.center().x(), rect.top() - fm.height()), "Z");
}

void QChart3DWidget::drawChart (QPainter& painter, const QRectF& rect, bool dark, bool fast) {

    const QColor bg      = dark ? QColor( 32,  33,  36) : QColor(255, 255, 255);
    const QColor fg      = dark ? QColor(220, 220, 220) : QColor( 40,  40,  40);
    const QColor pane    = dark ? QColor( 45,  46,  50) : QColor(244, 244, 247);
    const QColor gridC   = dark ? QColor( 78,  80,  86) : QColor(212, 212, 218);
    const QColor shadow  = dark ? QColor( 72,  74,  80) : QColor(200, 200, 206);
    const QColor dropC   = dark ? QColor(120, 120, 128) : QColor(150, 150, 158);
    const QColor contour = QColor( 15,  15,  15, 170);

    painter.save();

    painter.fillRect(rect, bg);
    painter.setRenderHint(QPainter::Antialiasing, fast == false);
    painter.setRenderHint(QPainter::TextAntialiasing, true);

    QRectF plot = rect.adjusted(10, 10, -10, -10);

    // Title.
    if (_title != "") {

        QFont font = painter.font();
        font.setBold(true);
        font.setPointSizeF(font.pointSizeF() * 1.25);

        painter.save();
        painter.setFont(font);
        painter.setPen(fg);

        QFontMetricsF fm(font);
        QRectF        titleRect(plot.left(), plot.top(), plot.width(), fm.height() + 4);

        painter.drawText(titleRect, Qt::AlignCenter, _title);
        painter.restore();

        plot.setTop(titleRect.bottom() + 4);
    }

    if (_message != "") {
        _screenPoints.clear();
        drawMessage(painter, plot, _message, fg);
        painter.restore();
        return;
    }

    // Color scale.
    bool heatMap = _chartStyle == HeatMapStyle;

    if (_colorScale) {

        QFontMetricsF fm(painter.font());
        double        labelWidth = 0;

        for (double v : niceTicks(_min[2], _max[2], 6)) {
            labelWidth = std::max(labelWidth, fm.horizontalAdvance(tickText(v)));
        }

        double barWidth = 14;
        double barRight = plot.right() - labelWidth - 10;
        QRectF bar(barRight - barWidth, plot.top() + plot.height() * 0.15, barWidth, plot.height() * 0.7);

        drawColorScale(painter, bar, fg);

        plot.setRight(bar.left() - 16);
    }

    // Projection.
    Projection proj;

    double az = heatMap ? 0.0  : _azimuth;
    double el = heatMap ? 90.0 : _elevation;

    proj.cosA    = std::cos(az * kPi / 180.0);
    proj.sinA    = std::sin(az * kPi / 180.0);
    proj.cosE    = std::cos(el * kPi / 180.0);
    proj.sinE    = std::sin(el * kPi / 180.0);
    // Scale so the box fits at any rotation (its widest extents are 2*sqrt(2)
    // across and 2*sqrt(3) high), leaving room for the axis labels.
    if (heatMap) {
        proj.scale = _zoom * std::min((plot.width() - 110) / 2.0, (plot.height() - 70) / 2.0);
    }else{
        proj.scale = _zoom * std::min((plot.width() - 110) / 2.83, (plot.height() - 50) / 3.46);
    }

    proj.scale   = std::max(10.0, proj.scale);
    proj.center  = plot.center() + _pan;
    proj.flatten = false;
    proj.floorZ  = -1.0;

    // Which walls are behind the data.
    double xb = proj.depth( 1, 0, 0) < proj.depth(-1, 0, 0) ?  1.0 : -1.0;
    double yb = proj.depth( 0, 1, 0) < proj.depth( 0,-1, 0) ?  1.0 : -1.0;
    double zb = proj.depth( 0, 0, 1) < proj.depth( 0, 0,-1) ?  1.0 : -1.0;

    if (heatMap) {
        zb = -1.0;
    }

    proj.floorZ = zb;

    // Ticks, normalized.
    QVector<double> ticks[3];
    QVector<double> nticks[3];

    for (int a=0; a<3; a++) {

        ticks[a] = niceTicks(_min[a], _max[a], 6);

        for (double v : ticks[a]) {
            nticks[a].push_back(normalize(a, v));
        }
    }

    auto polygon = [&proj](const double pts[][3], int count) {
        QPolygonF poly;
        for (int k=0; k<count; k++) {
            poly << proj.map(pts[k][0], pts[k][1], pts[k][2]);
        }
        return poly;
    };

    // Back panes and their grid lines.
    {
        painter.setPen(QPen(gridC, 1));
        painter.setBrush(pane);

        const double floorPane[4][3] = { {-1,-1,zb}, {1,-1,zb}, {1,1,zb}, {-1,1,zb} };
        const double xPane[4][3]     = { {xb,-1,-1}, {xb,1,-1}, {xb,1,1}, {xb,-1,1} };
        const double yPane[4][3]     = { {-1,yb,-1}, {1,yb,-1}, {1,yb,1}, {-1,yb,1} };

        painter.drawPolygon(polygon(floorPane, 4));

        if (heatMap == false) {
            painter.drawPolygon(polygon(xPane, 4));
            painter.drawPolygon(polygon(yPane, 4));
        }

        painter.setPen(QPen(gridC, 1));

        for (double t : nticks[0]) {
            painter.drawLine(proj.map(t, -1, zb), proj.map(t, 1, zb));
            if (heatMap == false) {
                painter.drawLine(proj.map(t, yb, -1), proj.map(t, yb, 1));
            }
        }

        for (double t : nticks[1]) {
            painter.drawLine(proj.map(-1, t, zb), proj.map(1, t, zb));
            if (heatMap == false) {
                painter.drawLine(proj.map(xb, t, -1), proj.map(xb, t, 1));
            }
        }

        if (heatMap == false) {
            for (double t : nticks[2]) {
                painter.drawLine(proj.map(xb, -1, t), proj.map(xb, 1, t));
                painter.drawLine(proj.map(-1, yb, t), proj.map(1, yb, t));
            }
        }
    }

    // Projected vertex positions and depths.
    int nv = _vertices.size();

    QVector<QPointF> sp(nv);
    QVector<double>  dp(nv);

    if (heatMap) {
        proj.flatten = true;
    }

    for (int i=0; i<nv; i++) {

        const Vertex& v = _vertices[i];

        if (v.valid) {
            sp[i] = proj.map(v.nx, v.ny, v.nz);
            dp[i] = proj.depth(v.nx, v.ny, v.nz);
        }
    }

    _screenPoints = sp;

    bool surfaceStyle = _chartStyle == SurfaceStyle || _chartStyle == WireframeStyle || _chartStyle == SurfaceWireframeStyle;

    // Projections of the data onto the back walls.
    if (_projections && heatMap == false && fast == false) {

        painter.setPen(Qt::NoPen);
        painter.setBrush(shadow);

        auto shadowPoint = [&](const Vertex& v, int wall) {
            if (wall == 0) return proj.map(xb,   v.ny, v.nz);
            if (wall == 1) return proj.map(v.nx, yb,   v.nz);
            return                proj.map(v.nx, v.ny, zb);
        };

        for (int wall=0; wall<3; wall++) {

            if (surfaceStyle) {

                painter.setPen(QPen(shadow, 0.8));

                for (const Face& f : _faces) {

                    QPolygonF poly;

                    for (int k=0; k<f.count; k++) {
                        poly << shadowPoint(_vertices[f.v[k]], wall);
                    }

                    painter.drawPolygon(poly);
                }

            }else if (_chartStyle == LineStyle) {

                painter.setPen(QPen(shadow, 1.5));
                painter.setBrush(Qt::NoBrush);

                for (const QVector<int>& line : _polylines) {

                    QPolygonF poly;

                    for (int idx : line) {

                        const Vertex& v = _vertices[idx];

                        if (v.valid == false) {
                            painter.drawPolyline(poly);
                            poly.clear();
                            continue;
                        }

                        poly << shadowPoint(v, wall);
                    }

                    painter.drawPolyline(poly);
                }

                painter.setBrush(shadow);

            }else{

                painter.setPen(Qt::NoPen);

                for (const Vertex& v : _vertices) {
                    if (v.valid) {
                        painter.drawEllipse(shadowPoint(v, wall), 2.0, 2.0);
                    }
                }
            }
        }
    }

    // Contours on the floor.
    bool floorContours   = heatMap == false && (_contourMode == FloorContours   || _contourMode == SurfaceFloorContours);
    bool surfaceContours = heatMap == false && (_contourMode == SurfaceContours || _contourMode == SurfaceFloorContours);
    bool heatContours    = heatMap && _contourMode != NoContours;

    if (floorContours && fast == false) {

        painter.setBrush(Qt::NoBrush);

        for (const Segment& s : _segments) {
            painter.setPen(QPen(mapColor(s.t), 1.4));
            painter.drawLine(proj.map(s.a[0], s.a[1], zb), proj.map(s.b[0], s.b[1], zb));
        }
    }

    // Drop lines.
    if (_dropLines && (_chartStyle == ScatterStyle || _chartStyle == LineStyle)) {

        painter.setPen(QPen(dropC, 0.8));

        for (int i=0; i<nv; i++) {
            if (_vertices[i].valid) {
                painter.drawLine(sp[i], proj.map(_vertices[i].nx, _vertices[i].ny, zb));
            }
        }
    }

    // The data.
    if (_chartStyle == ScatterStyle) {

        QVector<int> order;
        order.reserve(nv);

        for (int i=0; i<nv; i++) {
            if (_vertices[i].valid) {
                order.push_back(i);
            }
        }

        std::sort(order.begin(), order.end(), [&dp](int a, int b) { return dp[a] < dp[b]; });

        double radius = nv > 5000 ? 2.5 : 3.5;

        for (int i : order) {

            QColor c = mapColor((_vertices[i].nz + 1.0) * 0.5);

            painter.setPen(fast ? Qt::NoPen : QPen(c.darker(150), 0.8));
            painter.setBrush(c);
            painter.drawEllipse(sp[i], radius, radius);
        }

    }else if (_chartStyle == LineStyle) {

        painter.setBrush(Qt::NoBrush);

        for (const QVector<int>& line : _polylines) {

            for (int k=1; k<line.size(); k++) {

                const Vertex& a = _vertices[line[k-1]];
                const Vertex& b = _vertices[line[k]];

                if (a.valid == false || b.valid == false) {
                    continue;
                }

                painter.setPen(QPen(mapColor(((a.nz + b.nz) * 0.5 + 1.0) * 0.5), 1.6, Qt::SolidLine, Qt::RoundCap));
                painter.drawLine(sp[line[k-1]], sp[line[k]]);
            }
        }

    }else if (surfaceStyle || heatMap) {

        // Back to front.
        QVector<int>    order(_faces.size());
        QVector<double> fdepth(_faces.size());

        for (int fi=0; fi<_faces.size(); fi++) {

            const Face& f = _faces[fi];
            double      d = 0.0;

            for (int k=0; k<f.count; k++) {
                d += dp[f.v[k]];
            }

            fdepth[fi] = d / f.count;
            order[fi]  = fi;
        }

        if (heatMap == false) {
            std::sort(order.begin(), order.end(), [&fdepth](int a, int b) { return fdepth[a] < fdepth[b]; });
        }

        QPointF pts[4];

        for (int fi : order) {

            const Face& f = _faces[fi];

            for (int k=0; k<f.count; k++) {
                pts[k] = sp[f.v[k]];
            }

            QColor c = mapColor(f.t);

            if (_chartStyle == WireframeStyle) {

                painter.setPen(QPen(c, 1.0));
                painter.setBrush(Qt::NoBrush);

            }else if (heatMap) {

                painter.setPen(QPen(c, 0.8));
                painter.setBrush(c);

            }else{

                QColor shaded = QColor::fromRgbF(c.redF() * f.shade, c.greenF() * f.shade, c.blueF() * f.shade);

                painter.setBrush(shaded);

                if (_chartStyle == SurfaceWireframeStyle) {
                    painter.setPen(QPen(QColor(20, 20, 20, 140), 0.7));
                }else{
                    // Same color as the fill: hides antialiasing seams between faces.
                    painter.setPen(QPen(shaded, 0.8));
                }
            }

            painter.drawPolygon(pts, f.count);

            if (surfaceContours && fast == false && fi < _faceSegments.size()) {

                painter.setPen(QPen(_chartStyle == WireframeStyle ? fg : contour, 1.1));

                for (int si : _faceSegments[fi]) {
                    const Segment& s = _segments[si];
                    painter.drawLine(proj.map(s.a[0], s.a[1], s.a[2]), proj.map(s.b[0], s.b[1], s.b[2]));
                }
            }
        }

        if (heatContours && fast == false) {

            painter.setPen(QPen(contour, 1.1));

            for (const Segment& s : _segments) {
                painter.drawLine(proj.map(s.a[0], s.a[1], s.a[2]), proj.map(s.b[0], s.b[1], s.b[2]));
            }
        }
    }

    proj.flatten = false;

    // Axis tick labels. Each axis is labelled along the box edge nearest the viewer.
    painter.setPen(QPen(fg, 1));
    painter.setBrush(Qt::NoBrush);

    QFontMetricsF fm(painter.font());
    QPointF       boxCenter = proj.map(0, 0, zb);

    auto pickEdge = [&](double c0, double c1, auto pointOf, bool preferLeft) {

        double d0 = proj.depth(pointOf(c0).x(), pointOf(c0).y(), zb);
        double d1 = proj.depth(pointOf(c1).x(), pointOf(c1).y(), zb);

        if (std::fabs(d0 - d1) > 1e-9) {
            return d0 > d1 ? c0 : c1;
        }

        QPointF s0 = proj.map(pointOf(c0).x(), pointOf(c0).y(), zb);
        QPointF s1 = proj.map(pointOf(c1).x(), pointOf(c1).y(), zb);

        if (preferLeft) {
            return s0.x() < s1.x() ? c0 : c1;
        }

        return s0.y() > s1.y() ? c0 : c1;
    };

    // An axis seen end-on would stack all its labels in one spot. Skip it.
    auto edgeLength = [&proj](double x0, double y0, double z0, double x1, double y1, double z1) {
        QPointF d = proj.map(x1, y1, z1) - proj.map(x0, y0, z0);
        return std::sqrt(d.x() * d.x() + d.y() * d.y());
    };

    const double minEdge = 40.0;

    // X axis: an edge parallel to X on the floor (y = ye).
    if (edgeLength(-1, 0, zb, 1, 0, zb) > minEdge) {
        double  ye  = pickEdge(-1.0, 1.0, [](double c) { return QPointF(0.0, c); }, false);
        QPointF dir = unitDirection(boxCenter, proj.map(0, ye, zb), QPointF(0, 1));

        for (int k=0; k<nticks[0].size(); k++) {

            QPointF p = proj.map(nticks[0][k], ye, zb);

            painter.drawLine(p, p + dir * 4);
            drawCenteredText(painter, p + dir * (8 + fm.height() * 0.6), tickText(ticks[0][k]));
        }

        drawCenteredText(painter, proj.map(0, ye, zb) + dir * (16 + fm.height() * 1.6), _labels[0]);
    }

    // Y axis: an edge parallel to Y on the floor (x = xe).
    if (edgeLength(0, -1, zb, 0, 1, zb) > minEdge) {
        double  xe  = pickEdge(-1.0, 1.0, [](double c) { return QPointF(c, 0.0); }, true);
        QPointF dir = unitDirection(boxCenter, proj.map(xe, 0, zb), QPointF(-1, 0));

        double maxw = 0;

        for (int k=0; k<nticks[1].size(); k++) {

            QString text = tickText(ticks[1][k]);
            QPointF p    = proj.map(xe, nticks[1][k], zb);

            maxw = std::max(maxw, fm.horizontalAdvance(text));

            painter.drawLine(p, p + dir * 4);
            drawCenteredText(painter, p + dir * (8 + fm.horizontalAdvance(text) * 0.5 * std::fabs(dir.x()) + fm.height() * 0.5 * std::fabs(dir.y())), text);
        }

        drawCenteredText(painter, proj.map(xe, 0, zb) + dir * (20 + maxw * std::fabs(dir.x()) + fm.height() * 1.2), _labels[1]);
    }

    // Z axis: the vertical edge furthest to the left.
    if (heatMap == false && edgeLength(0, 0, -1, 0, 0, 1) > minEdge) {

        double cxs[4] = { -1,  1, 1, -1 };
        double cys[4] = { -1, -1, 1,  1 };
        int    best   = 0;

        for (int k=1; k<4; k++) {
            if (proj.map(cxs[k], cys[k], 0).x() < proj.map(cxs[best], cys[best], 0).x()) {
                best = k;
            }
        }

        QPointF dir = unitDirection(proj.map(0, 0, 0), proj.map(cxs[best], cys[best], 0), QPointF(-1, 0));
        dir = unitDirection(QPointF(0, 0), QPointF(dir.x(), 0), QPointF(-1, 0)); // Horizontal offset only.

        double maxw = 0;

        for (int k=0; k<nticks[2].size(); k++) {

            QString text = tickText(ticks[2][k]);
            QPointF p    = proj.map(cxs[best], cys[best], nticks[2][k]);

            maxw = std::max(maxw, fm.horizontalAdvance(text));

            painter.drawLine(p, p + dir * 4);
            drawCenteredText(painter, p + dir * (8 + fm.horizontalAdvance(text) * 0.5), text);
        }

        drawCenteredText(painter, proj.map(cxs[best], cys[best], 0) + dir * (20 + maxw + fm.horizontalAdvance(_labels[2]) * 0.5), _labels[2]);
    }

    painter.restore();
}

//
// Interaction.
//

void QChart3DWidget::mousePressEvent (QMouseEvent* event) {

    if (event->button() == Qt::LeftButton) {

        _dragging     = true;
        _panning      = (event->modifiers() & Qt::ShiftModifier) || _chartStyle == HeatMapStyle;
        _lastMousePos = event->pos();

        setCursor(_panning ? Qt::SizeAllCursor : Qt::ClosedHandCursor);
        QToolTip::hideText();

        event->accept();
        return;
    }

    QWidget::mousePressEvent(event);
}

void QChart3DWidget::mouseMoveEvent (QMouseEvent* event) {

    if (_dragging) {

        QPoint delta  = event->pos() - _lastMousePos;
        _lastMousePos = event->pos();

        if (_panning) {
            _pan += QPointF(delta);
        }else{
            _azimuth   += delta.x() * 0.5;
            _elevation += delta.y() * 0.5;
            _elevation  = std::max(-90.0, std::min(90.0, _elevation));

            if (_azimuth >  180.0) _azimuth -= 360.0;
            if (_azimuth < -180.0) _azimuth += 360.0;
        }

        update();
        event->accept();
        return;
    }

    // Hover: show the nearest point.
    int    best  = -1;
    double bestd = 8.0 * 8.0;

    for (int i=0; i<_screenPoints.size() && i<_vertices.size(); i++) {

        if (_vertices[i].valid == false) {
            continue;
        }

        QPointF d  = _screenPoints[i] - QPointF(event->pos());
        double  dd = d.x() * d.x() + d.y() * d.y();

        if (dd < bestd) {
            bestd = dd;
            best  = i;
        }
    }

    if (best >= 0) {

        const Vertex& v = _vertices[best];

        QToolTip::showText(mapToGlobal(event->pos()),
                           QString("[%1]  x=%2  y=%3  z=%4").arg(v.index).arg(v.x).arg(v.y).arg(v.z),
                           this, QRect(), 10000);
    }else{
        QToolTip::hideText();
    }

    QWidget::mouseMoveEvent(event);
}

void QChart3DWidget::mouseReleaseEvent (QMouseEvent* event) {

    if (event->button() == Qt::LeftButton && _dragging) {

        _dragging = false;
        _panning  = false;

        unsetCursor();
        update(); // Full quality redraw.

        event->accept();
        return;
    }

    QWidget::mouseReleaseEvent(event);
}

void QChart3DWidget::wheelEvent (QWheelEvent* event) {

    double steps = event->angleDelta().y() / 120.0;

    if (steps != 0.0) {
        _zoom *= std::pow(1.15, steps);
        _zoom  = std::max(0.2, std::min(20.0, _zoom));
        update();
    }

    event->accept();
}

void QChart3DWidget::keyPressEvent (QKeyEvent* event) {

    switch (event->key()) {
        case Qt::Key_Plus:
        case Qt::Key_Equal:
            _zoom = std::min(20.0, _zoom * 1.15);
            update();
            break;
        case Qt::Key_Minus:
            _zoom = std::max(0.2, _zoom / 1.15);
            update();
            break;
        case Qt::Key_Escape:
            resetView();
            break;
        default:
            QWidget::keyPressEvent(event);
            return;
    }

    event->accept();
}

void QChart3DWidget::leaveEvent (QEvent* event) {

    QToolTip::hideText();

    QWidget::leaveEvent(event);
}

void QChart3DWidget::printChart () {

    QPrinter printer;

    if (QPrintDialog(&printer, this).exec() != QDialog::Accepted) {
        return;
    }

    // Render at a higher resolution into an image, light colors for paper,
    // then scale it onto the page keeping the aspect ratio.
    const int ratio = 3;

    QImage image(size() * ratio, QImage::Format_ARGB32_Premultiplied);
    image.setDevicePixelRatio(ratio);

    {
        QPainter ip(&image);
        ip.setFont(font());
        drawChart(ip, QRectF(rect()), false, false);
    }

    QPainter painter(&printer);
    painter.setRenderHint(QPainter::SmoothPixmapTransform);

    QRect  page   = painter.viewport();
    QSize  target = size().scaled(page.size(), Qt::KeepAspectRatio);
    QRect  dest(page.topLeft(), target);

    dest.moveCenter(page.center());
    dest.moveTop(page.top());

    painter.drawImage(dest, image);
}

