// SPDX-FileCopyrightText: 2026 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#pragma once

#include <QtWidgets/QGraphicsView>
#include <QtWidgets/QGraphicsScene>
#include <QtWidgets/QGraphicsObject>
#include <QtWidgets/QGraphicsItem>
#include <QtGui/QPainterPath>
#include <QtGui/QColor>
#include <QtCore/QString>
#include <QtCore/QList>
#include <QtCore/QSet>
#include <QtCore/QHash>

class SeerDataDisplayEdgeItem;

//
// A parsed gdb value. Either a leaf (value text) or an aggregate (children).
//
struct SeerDataDisplayValue {
    QString                         name;           // Member name, "[3]", or "" for the root.
    QString                         key;            // Unique key within the display (for collapse/changed state).
    QString                         path;           // Gdb expression that reaches this value.
    QString                         value;          // Leaf text. Empty for aggregates.
    bool                            aggregate = false;
    QList<SeerDataDisplayValue>     children;
};

//
// Theme-aware colors for the display boxes and arrows.
//
struct SeerDataDisplayColors {
    QColor                          canvas;
    QColor                          background;
    QColor                          titleBackground;
    QColor                          border;
    QColor                          text;
    QColor                          dimText;
    QColor                          pointer;
    QColor                          changed;
    QColor                          selected;
    QColor                          edge;
    QColor                          grid;

    static const SeerDataDisplayColors&     colors ();
    static void                             setPrinting (bool printing);   // Use the light colors, whatever the theme.
};

//
// One DDD style "display". A box with a title ("N: expression") and the
// expression's value drawn as an indented tree of name = value rows.
//
class SeerDataDisplayItem : public QGraphicsObject {

    Q_OBJECT

    public:
        struct Row {
            QString         name;
            QString         value;
            QString         path;
            QString         key;
            int             depth     = 0;
            bool            aggregate = false;
            bool            collapsed = false;
            bool            pointer   = false;
            bool            changed   = false;
            QString         address;            // Pointer target, if 'pointer'.
        };

        // DDD's "Display Local Variables" and "Display Arguments" are displays of the
        // selected frame's locals or arguments, not of an expression.
        enum Kind {
            ExpressionDisplay,
            LocalsDisplay,
            ArgumentsDisplay
        };

        explicit SeerDataDisplayItem (int number, const QString& expression, QGraphicsItem* parent = nullptr);
       ~SeerDataDisplayItem ();

        int                                 number                  () const;
        Kind                                kind                    () const;
        void                                setKind                 (Kind kind);
        bool                                isFrameDisplay          () const;
        const QString&                      expression              () const;
        const QString&                      address                 () const;
        void                                setAddress              (const QString& address);
        const QString&                      dataType                () const;
        void                                setDataType             (const QString& type);
        const QString&                      scope                   () const;
        void                                setScope                (const QString& scope);
        bool                                hasResult               () const;
        bool                                hasError                () const;
        bool                                isOutOfScope            () const;
        void                                setOutOfScope           (bool outOfScope);
        bool                                isDisplayDisabled       () const;
        void                                setDisplayDisabled      (bool disabled);

        void                                setValue                (const QString& valueText);
        void                                setError                (const QString& message);

        int                                 rowAt                   (const QPointF& localPos) const;
        int                                 rowCount                () const;
        const Row&                          row                     (int index) const;
        int                                 rowIndexForPath         (const QString& path) const;
        bool                                pointerForPath          (const QString& path, QString* address) const;
        QPointF                             rowAnchor               (const QString& path, bool rightSide) const;
        QPointF                             titleAnchor             (bool rightSide) const;
        qreal                               titleHeight             () const;

        void                                toggleCollapsed         (const QString& key);
        void                                setAllCollapsed         (bool collapsed);

        void                                addEdge                 (SeerDataDisplayEdgeItem* edge);
        void                                removeEdge              (SeerDataDisplayEdgeItem* edge);
        const QList<SeerDataDisplayEdgeItem*>&
                                            edges                   () const;
        void                                adjustEdges             ();

        QRectF                              boundingRect            () const override;
        void                                paint                   (QPainter* painter, const QStyleOptionGraphicsItem* option, QWidget* widget) override;

        static QString                      dereferenceExpression   (const QString& path);

    protected:
        QVariant                            itemChange              (GraphicsItemChange change, const QVariant& value) override;
        void                                mousePressEvent         (QGraphicsSceneMouseEvent* event) override;
        void                                hoverMoveEvent          (QGraphicsSceneHoverEvent* event) override;

    private:
        bool                                showsRows               () const;
        void                                rebuildRows             ();
        void                                addRows                 (const SeerDataDisplayValue& value, int depth);
        void                                collectLeaves           (const SeerDataDisplayValue& value, QHash<QString,QString>& leaves) const;
        QRectF                              rowRect                 (int index) const;
        QRectF                              toggleRect              (int index) const;

        int                                 _number;
        Kind                                _kind;
        QString                             _expression;
        QString                             _address;
        QString                             _type;
        QString                             _scope;             // Function whose locals the expression uses. "" for globals.
        QString                             _error;
        bool                                _hasResult;
        bool                                _outOfScope;
        bool                                _disabled;          // DDD's disabled display. Shows "(disabled)" and isn't refreshed.
        bool                                _hadValue;          // Has had a valid value. _previousLeaves holds the last one.
        SeerDataDisplayValue                _root;
        QHash<QString,QString>              _previousLeaves;
        QSet<QString>                       _changed;
        QSet<QString>                       _collapsed;
        QList<Row>                          _rows;
        QList<SeerDataDisplayEdgeItem*>     _edges;

        qreal                               _width;
        qreal                               _height;
        qreal                               _titleHeight;
        qreal                               _rowHeight;
        qreal                               _nameColumn;
};

//
// An arrow from a pointer row in one display to another display.
//
class SeerDataDisplayEdgeItem : public QGraphicsItem {

    public:
        SeerDataDisplayEdgeItem (SeerDataDisplayItem* from, const QString& fromPath, SeerDataDisplayItem* to);
       ~SeerDataDisplayEdgeItem ();

        SeerDataDisplayItem*        from                    () const;
        SeerDataDisplayItem*        to                      () const;
        const QString&              fromPath                () const;
        const QString&              dataType                () const;
        void                        setDataType             (const QString& type);
        void                        detach                  ();
        void                        adjust                  ();

        QRectF                      boundingRect            () const override;
        void                        paint                   (QPainter* painter, const QStyleOptionGraphicsItem* option, QWidget* widget) override;

    private:
        SeerDataDisplayItem*        _from;
        SeerDataDisplayItem*        _to;
        QString                     _fromPath;
        QString                     _type;          // Type of what the pointer points to, for alias arrows.
        QPainterPath                _path;
        QPolygonF                   _arrow;
};

//
// The "Data Window". Holds the displays and the arrows between them.
//
class SeerDataDisplayGraphicsView : public QGraphicsView {

    Q_OBJECT

    public:
        explicit SeerDataDisplayGraphicsView (QWidget* parent = nullptr);
       ~SeerDataDisplayGraphicsView ();

        SeerDataDisplayItem*        createDisplay           (const QString& expression, SeerDataDisplayItem* from, const QString& fromPath);
        SeerDataDisplayEdgeItem*    addEdge                 (SeerDataDisplayItem* from, const QString& fromPath, SeerDataDisplayItem* to, const QString& type = QString());
        void                        removeEdge              (SeerDataDisplayEdgeItem* edge);
        void                        updateEdges             ();
        void                        placeDisplay            (SeerDataDisplayItem* display, SeerDataDisplayItem* from, const QString& fromPath);
        void                        removeDisplay           (SeerDataDisplayItem* display);
        void                        removeSelectedDisplays  ();
        void                        removeAllDisplays       ();
        void                        setSelectedDisabled     (bool disabled);
        void                        setDisplaysDisabled     (const QList<SeerDataDisplayItem*>& displays, bool disabled);
        void                        removeDisplays          (const QList<SeerDataDisplayItem*>& displays);
        void                        notifyDisplaysChanged   ();
        QList<SeerDataDisplayItem*> displays                () const;
        QList<SeerDataDisplayItem*> visibleDisplays         () const;
        SeerDataDisplayItem*        findDisplayByAddress    (const QString& address, const QString& type = QString()) const;
        SeerDataDisplayItem*        findDisplayByExpression (const QString& expression, const QString& scope = QString()) const;
        SeerDataDisplayItem*        findFrameDisplay        (SeerDataDisplayItem::Kind kind) const;

    public slots:
        void                        layoutGraph             ();
        void                        printGraph              ();
        void                        refreshColors           ();
        void                        zoomIn                  ();
        void                        zoomOut                 ();
        void                        zoomReset               ();

    signals:
        void                        dereferenceRequested    (SeerDataDisplayItem* display, QString path, QString address);
        void                        displayRequested        (QString expression);
        void                        refreshRequested        ();
        void                        displaysEnabled         (QList<SeerDataDisplayItem*> displays);
        void                        displaysChanged         ();
        void                        editDisplaysRequested   ();
        void                        frameDisplayToggled     (SeerDataDisplayItem::Kind kind);

    protected:
        void                        mouseDoubleClickEvent   (QMouseEvent* event) override;
        void                        contextMenuEvent        (QContextMenuEvent* event) override;
        void                        keyPressEvent           (QKeyEvent* event) override;
        void                        wheelEvent              (QWheelEvent* event) override;
        void                        drawBackground          (QPainter* painter, const QRectF& rect) override;

    private:
        SeerDataDisplayItem*        displayAt               (const QPoint& viewPos, int* rowIndex) const;
        QList<SeerDataDisplayItem*> childrenOf              (SeerDataDisplayItem* display) const;
        QRectF                      visibleBoundingRect     () const;
        qreal                       layoutNode              (SeerDataDisplayItem* display, qreal x, qreal y, QSet<SeerDataDisplayItem*>& visited, qreal& right);

        QGraphicsScene*             _scene;
        int                         _nextNumber;
};

