// SPDX-FileCopyrightText: 2021 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#pragma once

#include <QtWidgets/QWidget>
#include <QtGui/QColor>
#include <QtCore/QPointF>
#include <QtCore/QRectF>
#include <QtCore/QVector>
#include <QtCore/QString>

class QPainter;

//
// A self-contained 3D chart drawn with QPainter.
//
// The data is three arrays of values: X, Y, and Z. They are interpreted in
// one of two layouts:
//
//   Grid       X has nx values, Y has ny values, and Z has nx*ny values,
//              z = f(x,y). The surface follows the grid directly.
//   Scattered  X, Y, and Z each have N values, one point per index. A
//              surface is built by a Delaunay triangulation of the (x,y)
//              points.
//
// The 3D view is an orthographic projection of a unit box that the data is
// scaled into. Hidden surfaces are handled by drawing faces back to front
// (painter's algorithm), which is exact for height-field surfaces.
//
// Mouse: drag to rotate, shift+drag to pan, wheel to zoom.
// Keys:  '+' and '-' to zoom, 'Esc' to reset the view.
//

class QChart3DWidget : public QWidget {

    Q_OBJECT

    public:
        enum ChartStyle {
            ScatterStyle            = 0,
            LineStyle               = 1,
            SurfaceStyle            = 2,
            WireframeStyle          = 3,
            SurfaceWireframeStyle   = 4,
            HeatMapStyle            = 5
        };

        enum DataLayout {
            AutoLayout              = 0,
            GridLayout              = 1,
            ScatteredLayout         = 2
        };

        enum GridOrder {
            YMajorOrder             = 0,    // z[y][x] -- z[j*nx + i] = f(x[i], y[j])
            XMajorOrder             = 1     // z[x][y] -- z[i*ny + j] = f(x[i], y[j])
        };

        enum ContourMode {
            NoContours              = 0,
            SurfaceContours         = 1,
            FloorContours           = 2,
            SurfaceFloorContours    = 3
        };

        enum ColorMap {
            ViridisColorMap         = 0,
            PlasmaColorMap          = 1,
            JetColorMap             = 2,
            CoolWarmColorMap        = 3,
            GrayscaleColorMap       = 4
        };

        enum ViewPreset {
            IsometricView           = 0,
            TopView                 = 1,
            FrontView               = 2,
            SideView                = 3
        };

        explicit QChart3DWidget (QWidget* parent = 0);
       ~QChart3DWidget ();

        void                    setData                     (const QVector<double>& x, const QVector<double>& y, const QVector<double>& z);
        void                    setAxisLabels               (const QString& x, const QString& y, const QString& z);

        void                    setChartStyle               (ChartStyle style);
        ChartStyle              chartStyle                  () const;
        void                    setDataLayout               (DataLayout layout);
        DataLayout              dataLayout                  () const;
        void                    setGridOrder                (GridOrder order);
        GridOrder               gridOrder                   () const;
        void                    setContourMode              (ContourMode mode);
        ContourMode             contourMode                 () const;
        void                    setContourLevels            (int levels);
        int                     contourLevels               () const;
        void                    setDropLines                (bool flag);
        bool                    dropLines                   () const;
        void                    setProjections              (bool flag);
        bool                    projections                 () const;
        void                    setColorScale               (bool flag);
        bool                    colorScale                  () const;
        void                    setColorMap                 (ColorMap map);
        ColorMap                colorMap                    () const;
        void                    setTitle                    (const QString& title);
        const QString&          title                       () const;
        void                    setDarkTheme                (bool flag);
        bool                    darkTheme                   () const;

        void                    setViewPreset               (ViewPreset preset);

        const QString&          layoutDescription           () const;

        QSize                   sizeHint                    () const override;
        QSize                   minimumSizeHint             () const override;

    signals:
        void                    layoutChanged               (const QString& description);

    public slots:
        void                    resetView                   ();
        void                    printChart                  ();

    protected:
        void                    paintEvent                  (QPaintEvent* event) override;
        void                    mousePressEvent             (QMouseEvent* event) override;
        void                    mouseMoveEvent              (QMouseEvent* event) override;
        void                    mouseReleaseEvent           (QMouseEvent* event) override;
        void                    wheelEvent                  (QWheelEvent* event) override;
        void                    keyPressEvent               (QKeyEvent* event) override;
        void                    leaveEvent                  (QEvent* event) override;

    private:
        struct Vertex {
            double  x, y, z;            // Data values.
            double  nx, ny, nz;         // Normalized to [-1,1].
            int     index;              // Index into the Z array.
            bool    valid;              // All values finite.
        };

        struct Face {
            int     v[4];
            int     count;              // 3 or 4.
            double  t;                  // Color value [0,1].
            double  shade;              // Lighting factor.
        };

        struct Segment {
            double  a[3];               // Normalized coordinates.
            double  b[3];
            double  t;                  // Color value of the level.
        };

        struct Projection {
            double  cosA, sinA, cosE, sinE;
            double  scale;
            QPointF center;
            bool    flatten;            // Heat map: draw everything on the floor.
            double  floorZ;

            QPointF map                 (double x, double y, double z) const;
            double  depth               (double x, double y, double z) const;
        };

        void                    rebuild                     ();
        void                    triangulate                 ();
        void                    buildContours               ();
        QColor                  mapColor                    (double t) const;
        void                    drawChart                   (QPainter& painter, const QRectF& rect, bool dark, bool fast);
        void                    drawMessage                 (QPainter& painter, const QRectF& rect, const QString& text, const QColor& color);
        void                    drawColorScale              (QPainter& painter, const QRectF& rect, const QColor& fg);
        double                  normalize                   (int axis, double value) const;

        // Input data.
        QVector<double>         _x;
        QVector<double>         _y;
        QVector<double>         _z;
        QString                 _labels[3];

        // Options.
        ChartStyle              _chartStyle;
        DataLayout              _dataLayout;
        GridOrder               _gridOrder;
        ContourMode             _contourMode;
        int                     _contourLevels;
        bool                    _dropLines;
        bool                    _projections;
        bool                    _colorScale;
        ColorMap                _colorMap;
        QString                 _title;
        bool                    _darkTheme;

        // View.
        double                  _azimuth;
        double                  _elevation;
        double                  _zoom;
        QPointF                 _pan;
        bool                    _dragging;
        bool                    _panning;
        QPoint                  _lastMousePos;

        // Derived geometry.
        bool                    _isGrid;
        QString                 _description;
        QString                 _message;
        double                  _min[3];
        double                  _max[3];
        QVector<Vertex>         _vertices;
        QVector<Face>           _faces;
        QVector<QVector<int>>   _polylines;
        QVector<Segment>        _segments;
        QVector<QVector<int>>   _faceSegments;

        // Screen positions from the last paint, for hover lookups.
        QVector<QPointF>        _screenPoints;
};

