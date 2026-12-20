// SPDX-FileCopyrightText: 2026 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#include "SeerDataDisplayGraphicsView.h"
#include "SeerUtl.h"
#include <QtWidgets/QApplication>
#include <QtWidgets/QGraphicsSceneMouseEvent>
#include <QtWidgets/QGraphicsSceneHoverEvent>
#include <QtWidgets/QStyleOptionGraphicsItem>
#include <QtWidgets/QMenu>
#include <QtGui/QPainter>
#include <QtPrintSupport/QPrinter>
#include <QtPrintSupport/QPrintDialog>
#include <QtGui/QFontMetricsF>
#include <QtGui/QFontInfo>
#include <QtGui/QMouseEvent>
#include <QtGui/QContextMenuEvent>
#include <QtGui/QKeyEvent>
#include <QtGui/QWheelEvent>
#include <QAction>
#include <QtCore/QRegularExpression>
#include <QtCore/QtMath>
#include <QtCore/QDebug>
#include <algorithm>
#include <functional>

//
// Layout constants (in scene units).
//
static const qreal kPad         = 6.0;   // Inner padding of a display box.
static const qreal kIndent      = 14.0;  // Indentation per nesting level.
static const qreal kToggle      = 12.0;  // Width reserved for the expand/collapse triangle.
static const qreal kMaxValue    = 480.0; // Values wider than this are elided (full text in the tooltip).
static const qreal kGrid        = 16.0;  // Spacing of the background dots. Box sizes and positions snap to it.
static const qreal kHGap        = 4 * kGrid;  // Horizontal gap between a display and its dependents.
static const qreal kVGap        = kGrid;      // Vertical gap between displays.

// Round up to the next grid dot.
static qreal snapUp (qreal v) {
    return qCeil(v / kGrid) * kGrid;
}

// Round to the nearest grid dot.
static QPointF snapToGrid (const QPointF& p) {
    return QPointF(qRound(p.x() / kGrid) * kGrid, qRound(p.y() / kGrid) * kGrid);
}

// ---------------------------------------------------------------
// Value parsing.
//
// Gdb prints values like:
//
//     {data = 1, next = 0x4052c0, name = "abc", '\000' <repeats 12 times>, a = {1, 2, 3}}
//
// The text is split at top-level commas and " = " while honoring
// quotes, braces, parentheses, brackets and angle brackets.
// ---------------------------------------------------------------

static int findTopLevel (const QString& s, const QString& token, int from = 0) {

    int  brace   = 0;
    int  paren   = 0;
    int  bracket = 0;
    int  angle   = 0;
    bool dquote  = false;
    bool squote  = false;

    for (int i=from; i<s.length(); i++) {

        QChar c = s[i];

        if (dquote) {
            if (c == '\\') { i++; continue; }
            if (c == '"')  { dquote = false; }
            continue;
        }

        if (squote) {
            if (c == '\\') { i++; continue; }
            if (c == '\'') { squote = false; }
            continue;
        }

        if (brace == 0 && paren == 0 && bracket == 0 && angle == 0) {
            if (QStringView(s).mid(i, token.length()) == token) {
                return i;
            }
        }

        switch (c.unicode()) {
            case '"':  dquote = true; break;
            case '\'': squote = true; break;
            case '{':  brace++;       break;
            case '}':  brace--;       break;
            case '(':  paren++;       break;
            case ')':  paren--;       break;
            case '[':  bracket++;     break;
            case ']':  bracket--;     break;
            case '<':  angle++;       break;
            case '>':  if (angle > 0) angle--; break;
            default:                  break;
        }
    }

    return -1;
}

static QStringList splitTopLevel (const QString& s) {

    QStringList list;
    int         start = 0;

    while (true) {
        int index = findTopLevel(s, ",", start);

        if (index < 0) {
            QString last = s.mid(start).trimmed();
            if (last != "") {
                list.append(last);
            }
            break;
        }

        list.append(s.mid(start, index-start).trimmed());
        start = index + 1;
    }

    return list;
}

// Index of the '}' that closes the '{' at position 0. -1 if none.
static int matchingBrace (const QString& s) {

    int  depth  = 0;
    bool dquote = false;
    bool squote = false;

    for (int i=0; i<s.length(); i++) {

        QChar c = s[i];

        if (dquote) {
            if (c == '\\') { i++; continue; }
            if (c == '"')  { dquote = false; }
            continue;
        }

        if (squote) {
            if (c == '\\') { i++; continue; }
            if (c == '\'') { squote = false; }
            continue;
        }

        if (c == '"')  { dquote = true; continue; }
        if (c == '\'') { squote = true; continue; }

        if (c == '{') {
            depth++;
        }else if (c == '}') {
            depth--;
            if (depth == 0) {
                return i;
            }
        }
    }

    return -1;
}

// "list", "list->next", "a.b[3]" are simple postfix expressions that don't need parentheses.
static bool isPostfixExpression (const QString& expression) {

    static const QRegularExpression re("^[A-Za-z_]\\w*(?:(?:\\.|->)[A-Za-z_]\\w*|\\[\\d+\\])*$");

    return re.match(expression).hasMatch();
}

static QString rootPath (const QString& expression) {

    QString e = expression.trimmed();

    if (isPostfixExpression(e)) {
        return e;
    }

    return "(" + e + ")";
}

static QString memberPath (const QString& parentPath, const QString& name) {

    // The rows of a Locals or Args display are the variables themselves.
    if (parentPath == "") {
        return name;
    }

    // "(*list)" + "next" ==> "list->next"
    static const QRegularExpression derefRe("^\\(\\*(.+)\\)$");

    QRegularExpressionMatch match = derefRe.match(parentPath);

    if (match.hasMatch() && isPostfixExpression(match.captured(1))) {
        return match.captured(1) + "->" + name;
    }

    return parentPath + "." + name;
}

static void parseValue (SeerDataDisplayValue& node, const QString& text) {

    QString t = text.trimmed();

    // Pretty printers: "std::vector of length 3, capacity 3 = {1, 2, 3}".
    if (t.startsWith('{') == false && t.endsWith('}')) {

        int eq = findTopLevel(t, " = ");

        if (eq >= 0 && t.mid(eq+3).trimmed().startsWith('{')) {
            node.value = t.left(eq).trimmed();
            t          = t.mid(eq+3).trimmed();
        }
    }

    // A leaf. Note "{int (int)} 0x401136 <foo>" starts with '{' but is a function pointer.
    if (t.startsWith('{') == false || matchingBrace(t) != t.length()-1) {
        node.aggregate = false;
        node.value     = t;
        return;
    }

    QString inner = t.mid(1, t.length()-2).trimmed();

    if (inner == "" || inner == "...") {
        node.aggregate = false;
        node.value     = t;
        return;
    }

    node.aggregate = true;

    QStringList items = splitTopLevel(inner);

    bool named = false;
    for (const auto& item : items) {
        if (findTopLevel(item, " = ") >= 0) {
            named = true;
            break;
        }
    }

    if (named) {

        // A struct/class/union.
        //
        // Member names are identifiers, base classes ("<Base>"), map keys ("[1]"), or pretty
        // printer accessors ("get()"). An item
        // without a valid name continues the previous member's value, like the 2nd part of
        //     name = "abc", '\000' <repeats 12 times>
        //     v = std::vector of length 2, capacity 2 = {3, 4}
        static const QRegularExpression nameRe("^(?:<.*>|\\[.*\\]|[A-Za-z_][\\w:.]*(?:\\(\\))?)$");

        QStringList names;
        QStringList values;

        for (const auto& item : items) {

            int     eq   = findTopLevel(item, " = ");
            QString name = (eq >= 0) ? item.left(eq).trimmed() : QString();

            if (eq < 0 || nameRe.match(name).hasMatch() == false) {
                if (values.isEmpty() == false) {
                    values.last() += ", " + item;
                }
                continue;
            }

            names.append(name);
            values.append(item.mid(eq+3));
        }

        for (int i=0; i<names.size(); i++) {

            SeerDataDisplayValue child;
            child.name = names[i];
            child.key  = node.key + "/" + child.name;

            // Base classes ("<Base> = {...}") share the path of their derived object.
            if (child.name.startsWith('<')) {
                child.path = node.path;
            }else{
                child.path = memberPath(node.path, child.name);
            }

            parseValue(child, values[i]);

            node.children.append(child);
        }

    }else{

        // An array. Runs of identical values are printed as "value <repeats N times>".
        static const QRegularExpression repeatsRe("^(.*)\\s<repeats (\\d+) times>$", QRegularExpression::DotMatchesEverythingOption);

        int index = 0;

        for (const auto& item : items) {

            QString element = item;
            int     count   = 1;

            QRegularExpressionMatch match = repeatsRe.match(item);
            if (match.hasMatch()) {
                element = match.captured(1).trimmed();
                count   = match.captured(2).toInt();
            }

            SeerDataDisplayValue child;
            child.name = (count > 1) ? QString("[%1..%2]").arg(index).arg(index+count-1) : QString("[%1]").arg(index);
            child.key  = node.key + "/" + child.name;
            child.path = node.path + QString("[%1]").arg(index);

            parseValue(child, element);

            if (count > 1 && child.aggregate == false) {
                child.value += QString(" <%1x>").arg(count);
            }

            node.children.append(child);

            index += count;
        }
    }
}

// Returns the pointer's address ("0x4052c0") if 'value' looks like a non-null data pointer.
static QString pointerAddress (const QString& value) {

    static const QRegularExpression re("^(?:\\([^()]*\\)\\s*)?(0x[0-9a-fA-F]+)(?:\\s|$)");

    QRegularExpressionMatch match = re.match(value);

    if (match.hasMatch() == false) {
        return QString();
    }

    bool ok = false;
    qulonglong address = match.captured(1).toULongLong(&ok, 16);

    if (ok == false || address == 0) {
        return QString();
    }

    return "0x" + QString::number(address, 16);
}

// Fonts are given a pixel size (the screen size of the application font) so
// text scales with the boxes on any device. A point size would be scaled
// again by a printer's resolution.
static QFont displayFont () {
    QFont f = QApplication::font();
    f.setPixelSize(QFontInfo(f).pixelSize());
    return f;
}

static QFont titleFont () {
    QFont f = displayFont();
    f.setBold(true);
    return f;
}

// ---------------------------------------------------------------
// SeerDataDisplayColors
// ---------------------------------------------------------------

static bool g_printing = false;

void SeerDataDisplayColors::setPrinting (bool printing) {
    g_printing = printing;
}

const SeerDataDisplayColors& SeerDataDisplayColors::colors () {

    //                                 canvas                      background                  title                       border                      text                        dimText                     pointer                     changed                     selected                    edge                        grid
    static const SeerDataDisplayColors light { QColor(0xFF, 0xFF, 0xFF), QColor(0xFA, 0xFA, 0xFA), QColor(0xE4, 0xEA, 0xF4), QColor(0x88, 0x88, 0x88), QColor(0x22, 0x22, 0x22), QColor(0x77, 0x77, 0x77), QColor(0x1A, 0x52, 0xA8), QColor(0xFF, 0xF3, 0xC4), QColor(0xE0, 0x6C, 0x00), QColor(0x44, 0x44, 0x44), QColor(0xB4, 0xB4, 0xB4) };
    static const SeerDataDisplayColors dark  { QColor(0x2B, 0x2B, 0x2B), QColor(0x3A, 0x3A, 0x3A), QColor(0x34, 0x46, 0x60), QColor(0x77, 0x77, 0x77), QColor(0xEE, 0xEE, 0xEE), QColor(0xAA, 0xAA, 0xAA), QColor(0x6F, 0xA8, 0xF0), QColor(0x5A, 0x4A, 0x1A), QColor(0xFF, 0x9A, 0x3C), QColor(0xCC, 0xCC, 0xCC), QColor(0x55, 0x55, 0x55) };

    if (g_printing) {
        return light;
    }

    return Seer::isAutoColorThemeDark() ? dark : light;
}

// ---------------------------------------------------------------
// SeerDataDisplayItem
// ---------------------------------------------------------------

SeerDataDisplayItem::SeerDataDisplayItem (int number, const QString& expression, QGraphicsItem* parent) : QGraphicsObject(parent) {

    _number      = number;
    _kind        = ExpressionDisplay;
    _expression  = expression.trimmed();
    _hasResult   = false;
    _outOfScope  = false;
    _hadValue    = false;
    _disabled    = false;
    _width       = 0;
    _height      = 0;
    _titleHeight = 0;
    _rowHeight   = 0;
    _nameColumn  = 0;

    setFlags(QGraphicsItem::ItemIsMovable | QGraphicsItem::ItemIsSelectable | QGraphicsItem::ItemSendsGeometryChanges);
    setAcceptHoverEvents(true);
    setZValue(1);

    rebuildRows();
}

SeerDataDisplayItem::~SeerDataDisplayItem () {

    // Edges are owned by the scene. Just forget about them.
    const QList<SeerDataDisplayEdgeItem*> edges = _edges;

    _edges.clear();

    for (auto* edge : edges) {
        edge->detach();
    }
}

int SeerDataDisplayItem::number () const {
    return _number;
}

SeerDataDisplayItem::Kind SeerDataDisplayItem::kind () const {
    return _kind;
}

void SeerDataDisplayItem::setKind (Kind kind) {
    _kind = kind;
}

bool SeerDataDisplayItem::isFrameDisplay () const {
    return _kind != ExpressionDisplay;
}

const QString& SeerDataDisplayItem::expression () const {
    return _expression;
}

const QString& SeerDataDisplayItem::address () const {
    return _address;
}

void SeerDataDisplayItem::setAddress (const QString& address) {

    QString a = pointerAddress(address);

    // "&(expr)" can return a null address, which is still a valid address to compare.
    if (a == "" && address.contains(QRegularExpression("0x0+\\b"))) {
        a = "0x0";
    }

    _address = a;
}

const QString& SeerDataDisplayItem::dataType () const {
    return _type;
}

void SeerDataDisplayItem::setDataType (const QString& type) {
    _type = type;
}

const QString& SeerDataDisplayItem::scope () const {
    return _scope;
}

void SeerDataDisplayItem::setScope (const QString& scope) {
    _scope = scope;
}

bool SeerDataDisplayItem::hasResult () const {
    return _hasResult;
}

bool SeerDataDisplayItem::hasError () const {
    return _error != "";
}

bool SeerDataDisplayItem::isOutOfScope () const {
    return _outOfScope;
}

bool SeerDataDisplayItem::isDisplayDisabled () const {
    return _disabled;
}

// A disabled display shows just "(disabled)" and isn't refreshed. Its value is
// kept, and shown again when it's enabled. Its arrows stay, from the title.
void SeerDataDisplayItem::setDisplayDisabled (bool disabled) {

    if (_disabled == disabled) {
        return;
    }

    _disabled = disabled;

    // Highlights from before it was disabled are out of date.
    _changed.clear();

    rebuildRows();
}

// Are the rows the value's rows? Not for an error, a pending value, or a disabled display.
bool SeerDataDisplayItem::showsRows () const {
    return _disabled == false && _error == "" && _hasResult;
}

// Hide the display while its variable is out of scope, like DDD. It's still
// refreshed, and shown again when its value is valid. Its arrows hide with it.
void SeerDataDisplayItem::setOutOfScope (bool outOfScope) {

    _outOfScope = outOfScope;

    if (outOfScope) {
        setSelected(false);
    }

    setVisible(outOfScope == false);

    adjustEdges();
}

void SeerDataDisplayItem::setValue (const QString& valueText) {

    SeerDataDisplayValue root;
    root.path = isFrameDisplay() ? QString() : rootPath(_expression);

    parseValue(root, valueText);

    QHash<QString,QString> leaves;
    collectLeaves(root, leaves);

    // Highlight values that changed since the last valid value. That may be from
    // before an error, such as when the display comes back into scope.
    _changed.clear();

    if (_hadValue) {
        for (auto i = leaves.constBegin(); i != leaves.constEnd(); ++i) {
            auto p = _previousLeaves.constFind(i.key());
            if (p == _previousLeaves.constEnd() || p.value() != i.value()) {
                _changed.insert(i.key());
            }
        }
    }

    _previousLeaves = leaves;
    _root           = root;
    _error          = "";
    _hasResult      = true;
    _hadValue       = true;

    rebuildRows();
}

void SeerDataDisplayItem::setError (const QString& message) {

    _error     = message;
    _hasResult = true;
    _root      = SeerDataDisplayValue();

    // Keep the last valid values, to compare with when the value is valid again.
    _changed.clear();

    rebuildRows();
}

void SeerDataDisplayItem::collectLeaves (const SeerDataDisplayValue& value, QHash<QString,QString>& leaves) const {

    if (value.aggregate == false) {
        leaves.insert(value.key, value.value);
        return;
    }

    for (const auto& child : value.children) {
        collectLeaves(child, leaves);
    }
}

void SeerDataDisplayItem::rebuildRows () {

    prepareGeometryChange();

    _rows.clear();

    if (_disabled) {
        Row r;
        r.value = "(disabled)";
        _rows.append(r);

    }else if (_error != "") {
        Row r;
        r.value = _error;
        _rows.append(r);

    }else if (_hasResult == false) {
        Row r;
        r.value = "...";
        _rows.append(r);

    }else if (_root.aggregate == false) {
        Row r;
        r.value   = _root.value;
        r.path    = _root.path;
        r.key     = _root.key;
        r.changed = _changed.contains(_root.key);
        r.address = pointerAddress(_root.value);
        r.pointer = (r.address != "");
        _rows.append(r);

    }else{
        addRows(_root, 0);
    }

    // Compute the geometry.
    QFontMetricsF fm(displayFont());
    QFontMetricsF fmt(titleFont());

    _rowHeight   = fm.height() + 4;
    _titleHeight = fmt.height() + 6;
    _nameColumn  = 0;

    qreal valueWidth = 0;

    for (const auto& r : _rows) {
        if (r.name != "") {
            _nameColumn = qMax(_nameColumn, r.depth * kIndent + kToggle + fm.horizontalAdvance(r.name));
        }
        valueWidth = qMax(valueWidth, qMin(kMaxValue, fm.horizontalAdvance(r.value)));
    }

    qreal separator = (_nameColumn > 0) ? fm.horizontalAdvance(" = ") : 0;
    qreal title     = fmt.horizontalAdvance(QString("%1: %2").arg(_number).arg(_expression));

    // Box dimensions snap to the next grid dot.
    _width  = snapUp(qMax(80.0, qMax(title + 2*kPad, kPad + _nameColumn + separator + valueWidth + kPad + 2)));
    _height = snapUp(_titleHeight + _rows.size() * _rowHeight + 4);

    adjustEdges();
    update();
}

void SeerDataDisplayItem::addRows (const SeerDataDisplayValue& value, int depth) {

    for (const auto& child : value.children) {

        Row r;
        r.name      = child.name;
        r.path      = child.path;
        r.key       = child.key;
        r.depth     = depth;
        r.aggregate = child.aggregate;
        r.collapsed = child.aggregate && _collapsed.contains(child.key);

        if (child.aggregate) {

            r.value = r.collapsed ? (child.value != "" ? child.value + " {...}" : QString("{...}")) : child.value;

            // A collapsed aggregate is "changed" if anything inside it changed.
            if (r.collapsed) {
                for (const auto& k : _changed) {
                    if (k.startsWith(child.key + "/")) {
                        r.changed = true;
                        break;
                    }
                }
            }

        }else{
            r.value   = child.value;
            r.changed = _changed.contains(child.key);
            r.address = pointerAddress(child.value);
            r.pointer = (r.address != "");
        }

        _rows.append(r);

        if (child.aggregate && r.collapsed == false) {
            addRows(child, depth+1);
        }
    }
}

int SeerDataDisplayItem::rowCount () const {
    return _rows.size();
}

const SeerDataDisplayItem::Row& SeerDataDisplayItem::row (int index) const {
    return _rows[index];
}

QRectF SeerDataDisplayItem::rowRect (int index) const {
    return QRectF(0, _titleHeight + 2 + index * _rowHeight, _width, _rowHeight);
}

QRectF SeerDataDisplayItem::toggleRect (int index) const {

    QRectF rr = rowRect(index);
    qreal  x  = kPad + _rows[index].depth * kIndent;

    return QRectF(x, rr.center().y() - kToggle/2, kToggle, kToggle);
}

int SeerDataDisplayItem::rowAt (const QPointF& localPos) const {

    if (localPos.y() < _titleHeight + 2 || localPos.x() < 0 || localPos.x() > _width) {
        return -1;
    }

    int index = int((localPos.y() - _titleHeight - 2) / _rowHeight);

    if (index < 0 || index >= _rows.size()) {
        return -1;
    }

    // Error, pending, and disabled rows aren't real rows.
    if (showsRows() == false) {
        return -1;
    }

    return index;
}

int SeerDataDisplayItem::rowIndexForPath (const QString& path) const {

    if (showsRows() == false) {
        return -1;
    }

    for (int i=0; i<_rows.size(); i++) {
        if (_rows[i].path == path && _rows[i].aggregate == false) {
            return i;
        }
    }

    return -1;
}

// Finds the leaf value at 'path', even inside a collapsed aggregate.
// Returns false if there's no such leaf. 'address' is "" if the leaf isn't a non-null pointer.
static bool findPointer (const SeerDataDisplayValue& value, const QString& path, QString* address) {

    if (value.aggregate == false) {
        if (value.path == path) {
            *address = pointerAddress(value.value);
            return true;
        }
        return false;
    }

    for (const auto& child : value.children) {
        if (findPointer(child, path, address)) {
            return true;
        }
    }

    return false;
}

bool SeerDataDisplayItem::pointerForPath (const QString& path, QString* address) const {

    address->clear();

    if (_error != "" || _hasResult == false) {
        return false;
    }

    return findPointer(_root, path, address);
}

qreal SeerDataDisplayItem::titleHeight () const {
    return _titleHeight;
}

QPointF SeerDataDisplayItem::titleAnchor (bool rightSide) const {
    return mapToScene(QPointF(rightSide ? _width : 0, _titleHeight / 2));
}

QPointF SeerDataDisplayItem::rowAnchor (const QString& path, bool rightSide) const {

    int index = rowIndexForPath(path);

    // The row may be hidden inside a collapsed aggregate. Use the closest visible ancestor.
    if (index < 0 && showsRows()) {

        int bestLength = -1;

        for (int i=0; i<_rows.size(); i++) {
            const QString& p = _rows[i].path;
            if (p != "" && path.startsWith(p) && p.length() > bestLength) {
                bestLength = p.length();
                index      = i;
            }
        }
    }

    if (index < 0) {
        return titleAnchor(rightSide);
    }

    return mapToScene(QPointF(rightSide ? _width : 0, rowRect(index).center().y()));
}

void SeerDataDisplayItem::toggleCollapsed (const QString& key) {

    if (_collapsed.contains(key)) {
        _collapsed.remove(key);
    }else{
        _collapsed.insert(key);
    }

    rebuildRows();
}

void SeerDataDisplayItem::setAllCollapsed (bool collapsed) {

    _collapsed.clear();

    if (collapsed) {

        std::function<void(const SeerDataDisplayValue&)> collect = [&](const SeerDataDisplayValue& v) {
            for (const auto& child : v.children) {
                if (child.aggregate) {
                    _collapsed.insert(child.key);
                    collect(child);
                }
            }
        };

        collect(_root);
    }

    rebuildRows();
}

void SeerDataDisplayItem::addEdge (SeerDataDisplayEdgeItem* edge) {

    if (_edges.contains(edge) == false) {
        _edges.append(edge);
    }
}

void SeerDataDisplayItem::removeEdge (SeerDataDisplayEdgeItem* edge) {
    _edges.removeAll(edge);
}

const QList<SeerDataDisplayEdgeItem*>& SeerDataDisplayItem::edges () const {
    return _edges;
}

void SeerDataDisplayItem::adjustEdges () {

    for (auto* edge : _edges) {
        edge->adjust();
    }
}

QRectF SeerDataDisplayItem::boundingRect () const {
    return QRectF(0, 0, _width, _height);
}

void SeerDataDisplayItem::paint (QPainter* painter, const QStyleOptionGraphicsItem* option, QWidget* widget) {

    Q_UNUSED(option);
    Q_UNUSED(widget);

    const SeerDataDisplayColors& colors = SeerDataDisplayColors::colors();

    QFont         font  = displayFont();
    QFont         tfont = titleFont();
    QFontMetricsF fm(font);

    QRectF       box = boundingRect().adjusted(0.5, 0.5, -0.5, -0.5);
    QPainterPath shape;
    shape.addRoundedRect(box, 4, 4);

    painter->setRenderHint(QPainter::Antialiasing, true);

    // Background, title bar, and changed-value highlights, clipped to the rounded box.
    painter->save();
    painter->setClipPath(shape);
    painter->fillRect(box, colors.background);
    painter->fillRect(QRectF(box.left(), box.top(), box.width(), _titleHeight), colors.titleBackground);

    for (int i=0; i<_rows.size(); i++) {
        if (_rows[i].changed) {
            painter->fillRect(rowRect(i).adjusted(1, 0, -1, 0), colors.changed);
        }
    }

    painter->restore();

    // Border, and the line under the title.
    painter->setPen(isSelected() ? QPen(colors.selected, 2) : QPen(colors.border, 1));
    painter->setBrush(Qt::NoBrush);
    painter->drawPath(shape);
    painter->setPen(QPen(colors.border, 1));
    painter->drawLine(QPointF(box.left(), _titleHeight), QPointF(box.right(), _titleHeight));

    // Title.
    painter->setFont(tfont);
    painter->setPen(colors.text);
    painter->drawText(QRectF(kPad, 0, _width - 2*kPad, _titleHeight), Qt::AlignVCenter | Qt::AlignLeft, QString("%1: %2").arg(_number).arg(_expression));

    // Rows.
    qreal separatorWidth = fm.horizontalAdvance(" = ");

    for (int i=0; i<_rows.size(); i++) {

        const Row& r  = _rows[i];
        QRectF     rr = rowRect(i);

        painter->setFont(font);

        // Error/pending/disabled text.
        if (showsRows() == false) {
            QFont ifont = font;
            ifont.setItalic(true);
            painter->setFont(ifont);
            painter->setPen(colors.dimText);
            painter->drawText(QRectF(kPad, rr.top(), _width - 2*kPad, rr.height()), Qt::AlignVCenter | Qt::AlignLeft, fm.elidedText(r.value, Qt::ElideRight, kMaxValue));
            continue;
        }

        qreal valueX = kPad;

        if (_nameColumn > 0) {

            qreal x = kPad + r.depth * kIndent;

            // Expand/collapse triangle.
            if (r.aggregate) {

                QRectF    tr = toggleRect(i).adjusted(2, 2, -2, -2);
                QPolygonF triangle;

                if (r.collapsed) {
                    triangle << tr.topLeft() << QPointF(tr.right(), tr.center().y()) << tr.bottomLeft();
                }else{
                    triangle << tr.topLeft() << tr.topRight() << QPointF(tr.center().x(), tr.bottom());
                }

                painter->setPen(Qt::NoPen);
                painter->setBrush(colors.dimText);
                painter->drawPolygon(triangle);
                painter->setBrush(Qt::NoBrush);
            }

            x += kToggle;

            painter->setPen(colors.text);
            painter->drawText(QRectF(x, rr.top(), _nameColumn, rr.height()), Qt::AlignVCenter | Qt::AlignLeft, r.name);

            if (r.value != "") {
                painter->setPen(colors.dimText);
                painter->drawText(QRectF(kPad + _nameColumn, rr.top(), separatorWidth, rr.height()), Qt::AlignVCenter | Qt::AlignLeft, " = ");
            }

            valueX = kPad + _nameColumn + separatorWidth;
        }

        if (r.pointer) {
            QFont ufont = font;
            ufont.setUnderline(true);
            painter->setFont(ufont);
            painter->setPen(colors.pointer);
        }else if (r.aggregate) {
            painter->setPen(colors.dimText);
        }else{
            painter->setPen(colors.text);
        }

        painter->drawText(QRectF(valueX, rr.top(), _width - valueX - kPad, rr.height()), Qt::AlignVCenter | Qt::AlignLeft, fm.elidedText(r.value, Qt::ElideRight, kMaxValue));
    }
}

QVariant SeerDataDisplayItem::itemChange (GraphicsItemChange change, const QVariant& value) {

    // Displays are always aligned on a grid dot, whether dragged, placed, or laid out.
    if (change == QGraphicsItem::ItemPositionChange) {
        return snapToGrid(value.toPointF());
    }

    if (change == QGraphicsItem::ItemPositionHasChanged) {
        adjustEdges();
    }else if (change == QGraphicsItem::ItemSelectedHasChanged) {
        update();
    }

    return QGraphicsObject::itemChange(change, value);
}

void SeerDataDisplayItem::mousePressEvent (QGraphicsSceneMouseEvent* event) {

    if (event->button() == Qt::LeftButton) {

        int index = rowAt(event->pos());

        if (index >= 0 && _rows[index].aggregate && toggleRect(index).adjusted(-3, -3, 3, 3).contains(event->pos())) {
            toggleCollapsed(_rows[index].key);
            event->accept();
            return;
        }
    }

    QGraphicsObject::mousePressEvent(event);
}

void SeerDataDisplayItem::hoverMoveEvent (QGraphicsSceneHoverEvent* event) {

    int index = rowAt(event->pos());

    if (index < 0) {
        QString tip = QString("%1: %2").arg(_number).arg(_expression);
        if (_disabled) {
            tip += "\n(disabled)";
        }else if (_error != "") {
            tip += "\n" + _error;
        }
        setToolTip(tip);

    }else{
        const Row& r = _rows[index];

        QString tip = (r.name == "") ? r.value : r.name + " = " + r.value;

        if (r.pointer) {
            tip += "\n\nDouble-click to display " + dereferenceExpression(r.path);
        }else if (r.aggregate) {
            tip += "\n\nDouble-click to show/hide details";
        }

        setToolTip(tip);
    }

    QGraphicsObject::hoverMoveEvent(event);
}

QString SeerDataDisplayItem::dereferenceExpression (const QString& path) {

    if (isPostfixExpression(path)) {
        return "*" + path;
    }

    return "*(" + path + ")";
}

// ---------------------------------------------------------------
// SeerDataDisplayEdgeItem
// ---------------------------------------------------------------

SeerDataDisplayEdgeItem::SeerDataDisplayEdgeItem (SeerDataDisplayItem* from, const QString& fromPath, SeerDataDisplayItem* to) : QGraphicsItem() {

    _from     = from;
    _to       = to;
    _fromPath = fromPath;

    setZValue(0);
    setAcceptedMouseButtons(Qt::NoButton);

    _from->addEdge(this);
    _to->addEdge(this);
}

SeerDataDisplayEdgeItem::~SeerDataDisplayEdgeItem () {
    detach();
}

SeerDataDisplayItem* SeerDataDisplayEdgeItem::from () const {
    return _from;
}

SeerDataDisplayItem* SeerDataDisplayEdgeItem::to () const {
    return _to;
}

const QString& SeerDataDisplayEdgeItem::fromPath () const {
    return _fromPath;
}

const QString& SeerDataDisplayEdgeItem::dataType () const {
    return _type;
}

void SeerDataDisplayEdgeItem::setDataType (const QString& type) {
    _type = type;
}

void SeerDataDisplayEdgeItem::detach () {

    if (_from) {
        _from->removeEdge(this);
    }

    if (_to) {
        _to->removeEdge(this);
    }

    _from = nullptr;
    _to   = nullptr;
}

// Where the line from 'inside' (in 'rect') towards 'outside' crosses the rect's border.
static QPointF borderPoint (const QRectF& rect, const QPointF& inside, const QPointF& outside) {

    QPointF d = outside - inside;
    qreal   t = 1.0;

    if (d.x() > 0) {
        t = qMin(t, (rect.right()  - inside.x()) / d.x());
    }else if (d.x() < 0) {
        t = qMin(t, (rect.left()   - inside.x()) / d.x());
    }

    if (d.y() > 0) {
        t = qMin(t, (rect.bottom() - inside.y()) / d.y());
    }else if (d.y() < 0) {
        t = qMin(t, (rect.top()    - inside.y()) / d.y());
    }

    return inside + d * qMax(0.0, t);
}

void SeerDataDisplayEdgeItem::adjust () {

    if (_from == nullptr || _to == nullptr) {
        return;
    }

    // Hidden while either end is out of scope.
    setVisible(_from->isVisible() && _to->isVisible());

    prepareGeometryChange();

    _path  = QPainterPath();
    _arrow = QPolygonF();

    QPointF start;
    QPointF end;
    QPointF towards; // The point the arrow head comes from.

    if (_from == _to) {

        // A pointer back into its own display. Loop around the right side to the title.
        start   = _from->rowAnchor(_fromPath, true);
        end     = _from->titleAnchor(true);
        towards = end + QPointF(40, 0);

        _path.moveTo(start);
        _path.cubicTo(start + QPointF(40, 0), towards, end);

    }else{

        // Like DDD, a straight line between the two boxes, cut off where it crosses each
        // box's border, so it can leave and arrive on any of the four sides. It starts from
        // the pointer row's height, so an arrow to a box beside it leaves next to its row.
        QRectF fr = _from->sceneBoundingRect();
        QRectF tr = _to->sceneBoundingRect();

        QPointF from(fr.center().x(), _from->rowAnchor(_fromPath, true).y());
        QPointF to = tr.center();

        start = borderPoint(fr, from, to);
        end   = borderPoint(tr, to, from);

        // Overlapping boxes. Just join the centers.
        if (fr.intersects(tr)) {
            start = from;
            end   = to;
        }

        towards = start;

        _path.moveTo(start);
        _path.lineTo(end);
    }

    // The arrow head.
    QLineF line(towards, end);

    if (line.length() > 0.1) {

        qreal   angle = qDegreesToRadians(line.angle());
        qreal   size  = 9.0;
        QPointF p1    = end + QPointF(-qCos(angle - M_PI/7) * size,  qSin(angle - M_PI/7) * size);
        QPointF p2    = end + QPointF(-qCos(angle + M_PI/7) * size,  qSin(angle + M_PI/7) * size);

        _arrow << end << p1 << p2;
    }

    // Small dot at the pointer's end.
    _path.addEllipse(start, 2.5, 2.5);

    update();
}

QRectF SeerDataDisplayEdgeItem::boundingRect () const {
    return _path.boundingRect().united(_arrow.boundingRect()).adjusted(-6, -6, 6, 6);
}

void SeerDataDisplayEdgeItem::paint (QPainter* painter, const QStyleOptionGraphicsItem* option, QWidget* widget) {

    Q_UNUSED(option);
    Q_UNUSED(widget);

    const SeerDataDisplayColors& colors = SeerDataDisplayColors::colors();

    painter->setRenderHint(QPainter::Antialiasing, true);
    painter->setPen(QPen(colors.edge, 1.5));
    painter->setBrush(Qt::NoBrush);
    painter->drawPath(_path);

    painter->setPen(Qt::NoPen);
    painter->setBrush(colors.edge);
    painter->drawPolygon(_arrow);
}

// ---------------------------------------------------------------
// SeerDataDisplayGraphicsView
// ---------------------------------------------------------------

SeerDataDisplayGraphicsView::SeerDataDisplayGraphicsView (QWidget* parent) : QGraphicsView(parent) {

    _scene      = new QGraphicsScene(this);
    _nextNumber = 1;

    setScene(_scene);
    setRenderHint(QPainter::Antialiasing, true);
    setDragMode(QGraphicsView::RubberBandDrag);
    setAlignment(Qt::AlignLeft | Qt::AlignTop);
    setTransformationAnchor(QGraphicsView::AnchorUnderMouse);
    setViewportUpdateMode(QGraphicsView::BoundingRectViewportUpdate);

    refreshColors();
}

SeerDataDisplayGraphicsView::~SeerDataDisplayGraphicsView () {
}

QList<SeerDataDisplayItem*> SeerDataDisplayGraphicsView::displays () const {

    QList<SeerDataDisplayItem*> list;

    for (auto* item : _scene->items()) {
        if (auto* d = dynamic_cast<SeerDataDisplayItem*>(item)) {
            list.append(d);
        }
    }

    std::sort(list.begin(), list.end(), [](SeerDataDisplayItem* a, SeerDataDisplayItem* b) { return a->number() < b->number(); });

    return list;
}

QList<SeerDataDisplayItem*> SeerDataDisplayGraphicsView::visibleDisplays () const {

    QList<SeerDataDisplayItem*> list;

    for (auto* d : displays()) {
        if (d->isOutOfScope() == false) {
            list.append(d);
        }
    }

    return list;
}

// Bounds of what's shown. Out of scope displays and their arrows are left out.
QRectF SeerDataDisplayGraphicsView::visibleBoundingRect () const {

    QRectF rect;

    for (auto* item : _scene->items()) {
        if (item->isVisible()) {
            rect |= item->sceneBoundingRect();
        }
    }

    return rect;
}

// Type text in a form that compares well. "const struct Node *" -> "Node*".
static QString normalizeType (const QString& type) {

    static const QRegularExpression qualifiers("\\b(?:const|volatile|struct|class|union|enum)\\b");
    static const QRegularExpression spaces("\\s*([*&()\\[\\],<>])\\s*");

    QString t = type;

    t.remove(qualifiers);
    t = t.simplified();
    t.replace(spaces, "\\1");

    return t;
}

//
// The display showing the data at 'address'. If 'type' is given, the display's type must
// match too. A struct and its first member share an address, and the type tells them apart.
// A display whose type isn't known yet matches on the address alone.
//
SeerDataDisplayItem* SeerDataDisplayGraphicsView::findDisplayByAddress (const QString& address, const QString& type) const {

    if (address == "") {
        return nullptr;
    }

    QString wanted = normalizeType(type);

    for (auto* d : displays()) {

        if (d->isOutOfScope() || d->isDisplayDisabled() || d->address().compare(address, Qt::CaseInsensitive) != 0) {
            continue;
        }

        if (wanted != "" && d->dataType() != "" && normalizeType(d->dataType()) != wanted) {
            continue;
        }

        return d;
    }

    return nullptr;
}

//
// The display of 'expression'. A display that uses a function's locals only matches
// in that function, so the same expression in another function is a different display.
// With no 'scope' given, any display of the expression matches.
//
SeerDataDisplayItem* SeerDataDisplayGraphicsView::findDisplayByExpression (const QString& expression, const QString& scope) const {

    for (auto* d : displays()) {

        // "Locals" and "Args" aren't expressions. Someone's variable may have that name.
        if (d->isFrameDisplay() || d->expression() != expression.trimmed()) {
            continue;
        }

        if (scope == "" || d->scope() == "" || d->scope() == scope) {
            return d;
        }
    }

    return nullptr;
}

SeerDataDisplayItem* SeerDataDisplayGraphicsView::findFrameDisplay (SeerDataDisplayItem::Kind kind) const {

    for (auto* d : displays()) {
        if (d->kind() == kind) {
            return d;
        }
    }

    return nullptr;
}

SeerDataDisplayItem* SeerDataDisplayGraphicsView::createDisplay (const QString& expression, SeerDataDisplayItem* from, const QString& fromPath) {

    SeerDataDisplayItem* display = new SeerDataDisplayItem(_nextNumber++, expression);

    _scene->addItem(display);

    placeDisplay(display, from, fromPath);

    if (from) {
        addEdge(from, fromPath, display);
    }

    emit displaysChanged();

    return display;
}

SeerDataDisplayEdgeItem* SeerDataDisplayGraphicsView::addEdge (SeerDataDisplayItem* from, const QString& fromPath, SeerDataDisplayItem* to, const QString& type) {

    // Don't add the same arrow twice.
    for (auto* edge : from->edges()) {
        if (edge->from() == from && edge->to() == to && edge->fromPath() == fromPath) {
            return edge;
        }
    }

    SeerDataDisplayEdgeItem* edge = new SeerDataDisplayEdgeItem(from, fromPath, to);

    edge->setDataType(type);

    _scene->addItem(edge);

    edge->adjust();

    return edge;
}

void SeerDataDisplayGraphicsView::removeEdge (SeerDataDisplayEdgeItem* edge) {

    if (edge == nullptr) {
        return;
    }

    edge->detach();
    _scene->removeItem(edge);
    delete edge;
}

//
// Make the arrows match the current pointer values.
//
// An arrow to the pointer's own dependent display ("*path") always stays. That display
// re-evaluates its expression, so it follows the pointer by itself. Any other arrow goes
// to a display that was picked by address. If the pointer now holds a different address,
// the arrow moves to the display at that address, or is removed if none is displayed.
// A null pointer, or a pointer row that no longer exists, also removes it.
//
void SeerDataDisplayGraphicsView::updateEdges () {

    for (auto* display : displays()) {

        const QList<SeerDataDisplayEdgeItem*> edges = display->edges();

        for (auto* edge : edges) {

            if (edge->from() != display) {
                continue;
            }

            SeerDataDisplayItem* to   = edge->to();
            QString              path = edge->fromPath();

            if (to->expression() == SeerDataDisplayItem::dereferenceExpression(path)) {
                continue;
            }

            // Leave the arrow alone until both displays have a value again (e.g. out of scope).
            // It's hidden meanwhile.
            if (display->hasResult() == false || display->hasError() || to->isOutOfScope()) {
                continue;
            }

            // Disabled displays aren't refreshed. Their arrows stay as they were.
            if (display->isDisplayDisabled() || to->isDisplayDisabled()) {
                continue;
            }

            QString address;
            bool    found = display->pointerForPath(path, &address);

            QString type = edge->dataType();

            if (found && address != "" && to->address().compare(address, Qt::CaseInsensitive) == 0) {
                continue;
            }

            SeerDataDisplayItem* target = nullptr;

            if (found && address != "") {
                target = findDisplayByAddress(address, type);
            }

            removeEdge(edge);

            if (target) {
                addEdge(display, path, target, type);
            }
        }
    }
}

void SeerDataDisplayGraphicsView::placeDisplay (SeerDataDisplayItem* display, SeerDataDisplayItem* from, const QString& fromPath) {

    QList<SeerDataDisplayItem*> others = displays();
    others.removeAll(display);

    QPointF pos(kVGap, kVGap);

    if (from) {
        // Dependent displays go to the right of the pointer that created them.
        QPointF anchor = from->rowAnchor(fromPath, true);
        pos = QPointF(from->sceneBoundingRect().right() + kHGap, anchor.y() - display->titleHeight() / 2);

    }else{
        // Independent displays go below everything else.
        for (auto* d : others) {
            pos.setY(qMax(pos.y(), d->sceneBoundingRect().bottom() + kVGap));
        }
    }

    // Bump down until there's no overlap.
    for (int tries=0; tries<1000; tries++) {

        QRectF r(pos, display->boundingRect().size());
        bool   moved = false;

        for (auto* d : others) {
            QRectF o = d->sceneBoundingRect();
            if (o.adjusted(-kVGap/2, -kVGap/2, kVGap/2, kVGap/2).intersects(r)) {
                pos.setY(o.bottom() + kVGap);
                moved = true;
                break;
            }
        }

        if (moved == false) {
            break;
        }
    }

    display->setPos(pos);

    ensureVisible(display, 20, 20);
}

void SeerDataDisplayGraphicsView::removeDisplay (SeerDataDisplayItem* display) {

    if (display == nullptr) {
        return;
    }

    const QList<SeerDataDisplayEdgeItem*> edges = display->edges();

    for (auto* edge : edges) {
        removeEdge(edge);
    }

    _scene->removeItem(display);
    display->deleteLater();

    if (displays().isEmpty()) {
        _nextNumber = 1;
    }

    emit displaysChanged();
}

void SeerDataDisplayGraphicsView::removeSelectedDisplays () {

    for (auto* item : _scene->selectedItems()) {
        if (auto* d = dynamic_cast<SeerDataDisplayItem*>(item)) {
            removeDisplay(d);
        }
    }
}

void SeerDataDisplayGraphicsView::setSelectedDisabled (bool disabled) {

    QList<SeerDataDisplayItem*> selected;

    for (auto* item : _scene->selectedItems()) {
        if (auto* d = dynamic_cast<SeerDataDisplayItem*>(item)) {
            selected.append(d);
        }
    }

    setDisplaysDisabled(selected, disabled);
}

void SeerDataDisplayGraphicsView::setDisplaysDisabled (const QList<SeerDataDisplayItem*>& displays, bool disabled) {

    QList<SeerDataDisplayItem*> changed;

    for (auto* d : displays) {
        if (d->isDisplayDisabled() != disabled) {
            d->setDisplayDisabled(disabled);
            changed.append(d);
        }
    }

    if (changed.isEmpty()) {
        return;
    }

    emit displaysChanged();

    // Enabled displays need a fresh value.
    if (disabled == false) {
        emit displaysEnabled(changed);
    }
}

void SeerDataDisplayGraphicsView::removeDisplays (const QList<SeerDataDisplayItem*>& displays) {

    for (auto* d : displays) {
        removeDisplay(d);
    }
}

void SeerDataDisplayGraphicsView::notifyDisplaysChanged () {
    emit displaysChanged();
}

void SeerDataDisplayGraphicsView::removeAllDisplays () {

    for (auto* d : displays()) {
        removeDisplay(d);
    }

    _nextNumber = 1;
}

QList<SeerDataDisplayItem*> SeerDataDisplayGraphicsView::childrenOf (SeerDataDisplayItem* display) const {

    QList<SeerDataDisplayEdgeItem*> outgoing;

    for (auto* edge : display->edges()) {
        if (edge->from() == display && edge->to() != display && edge->to()->isOutOfScope() == false) {
            outgoing.append(edge);
        }
    }

    // In the order of the pointer rows in the display.
    std::sort(outgoing.begin(), outgoing.end(), [display](SeerDataDisplayEdgeItem* a, SeerDataDisplayEdgeItem* b) {
        int ra = display->rowIndexForPath(a->fromPath());
        int rb = display->rowIndexForPath(b->fromPath());
        if (ra != rb) {
            return ra < rb;
        }
        return a->to()->number() < b->to()->number();
    });

    QList<SeerDataDisplayItem*> children;

    for (auto* edge : outgoing) {
        if (children.contains(edge->to()) == false) {
            children.append(edge->to());
        }
    }

    return children;
}

// Places 'display' at x,y and its dependents to its right, stacked downward.
// Returns the bottom of the subtree. 'right' is grown to the subtree's right edge.
qreal SeerDataDisplayGraphicsView::layoutNode (SeerDataDisplayItem* display, qreal x, qreal y, QSet<SeerDataDisplayItem*>& visited, qreal& right) {

    display->setPos(x, y);

    right = qMax(right, x + display->boundingRect().width());

    qreal bottom = y + display->boundingRect().height();
    qreal childY = y;
    qreal childX = x + display->boundingRect().width() + kHGap;

    for (auto* child : childrenOf(display)) {

        if (visited.contains(child)) {
            continue;
        }

        visited.insert(child);

        qreal b = layoutNode(child, childX, childY, visited, right);

        childY = b + kVGap;
        bottom = qMax(bottom, b);
    }

    return bottom;
}

void SeerDataDisplayGraphicsView::layoutGraph () {

    // Lay out the displays as trees. Roots are displays that nothing else
    // points to. They're placed side by side, left to right, like DDD's
    // 'Layout Graph'. Each root's dependents go to its right, and the next
    // root starts past the whole tree. A tree that would go past the right
    // edge of the window wraps to a new row. Displays only reachable through
    // a cycle are picked up afterwards, in display number order.
    QList<SeerDataDisplayItem*> all = visibleDisplays();
    QList<SeerDataDisplayItem*> roots;

    for (auto* d : all) {

        bool hasParent = false;

        for (auto* edge : d->edges()) {
            if (edge->to() == d && edge->from() != d && edge->from()->isOutOfScope() == false) {
                hasParent = true;
                break;
            }
        }

        if (hasParent == false) {
            roots.append(d);
        }
    }

    for (auto* d : all) {
        if (roots.contains(d) == false) {
            roots.append(d);
        }
    }

    // The visible width of the window, in scene units (accounts for zoom).
    qreal maxRight = mapToScene(viewport()->rect()).boundingRect().width() - kVGap;

    QSet<SeerDataDisplayItem*> visited;
    qreal                      x         = kVGap;
    qreal                      rowTop    = kVGap;
    qreal                      rowBottom = kVGap;

    for (auto* root : roots) {

        if (visited.contains(root)) {
            continue;
        }

        QSet<SeerDataDisplayItem*> before = visited;

        visited.insert(root);

        qreal right  = x;
        qreal bottom = layoutNode(root, x, rowTop, visited, right);

        // Too wide for this row? Move the whole tree to the start of a new row.
        // A tree wider than the window gets a row of its own.
        if (right > maxRight && x > kVGap) {

            QPointF delta(kVGap - x, rowBottom + 2 * kVGap - rowTop);

            for (auto* d : visited) {
                if (before.contains(d) == false) {
                    d->setPos(d->pos() + delta);
                }
            }

            rowTop  += delta.y();
            right   += delta.x();
            bottom  += delta.y();
        }

        rowBottom = qMax(rowBottom, bottom);
        x         = right + kHGap;
    }

    _scene->setSceneRect(visibleBoundingRect().adjusted(-kVGap, -kVGap, kVGap, kVGap));
}

void SeerDataDisplayGraphicsView::printGraph () {

    if (visibleDisplays().isEmpty()) {
        return;
    }

    QPrinter     printer(QPrinter::HighResolution);
    QPrintDialog dialog(&printer, this);

    dialog.setWindowTitle("Print DataDisplay Graph");

    if (dialog.exec() != QDialog::Accepted) {
        return;
    }

    // Print the whole graph, not just the visible part. No selection
    // highlight or grid dots, and light colors on white paper.
    const QList<QGraphicsItem*> selected = _scene->selectedItems();
    _scene->clearSelection();

    SeerDataDisplayColors::setPrinting(true);

    QRectF source = visibleBoundingRect().adjusted(-kGrid, -kGrid, kGrid, kGrid);
    QRectF page   = printer.pageLayout().paintRectPixels(printer.resolution());

    // Print at about screen size. Shrink to fit the page if it's too big.
    qreal natural = qreal(printer.resolution()) / qMax(1, logicalDpiX());
    qreal fit     = qMin(page.width() / source.width(), page.height() / source.height());
    qreal scale   = qMin(natural, fit);

    QPainter painter(&printer);
    painter.setRenderHint(QPainter::Antialiasing, true);
    painter.setRenderHint(QPainter::TextAntialiasing, true);

    _scene->render(&painter, QRectF(0, 0, source.width() * scale, source.height() * scale), source, Qt::KeepAspectRatio);

    painter.end();

    SeerDataDisplayColors::setPrinting(false);

    for (auto* item : selected) {
        item->setSelected(true);
    }
}

void SeerDataDisplayGraphicsView::refreshColors () {

    setBackgroundBrush(SeerDataDisplayColors::colors().canvas);

    for (auto* item : _scene->items()) {
        item->update();
    }
}

void SeerDataDisplayGraphicsView::zoomIn () {
    scale(1.15, 1.15);
}

void SeerDataDisplayGraphicsView::zoomOut () {
    scale(1.0/1.15, 1.0/1.15);
}

void SeerDataDisplayGraphicsView::zoomReset () {
    resetTransform();
}

SeerDataDisplayItem* SeerDataDisplayGraphicsView::displayAt (const QPoint& viewPos, int* rowIndex) const {

    for (auto* item : items(viewPos)) {
        if (auto* d = dynamic_cast<SeerDataDisplayItem*>(item)) {
            if (rowIndex) {
                *rowIndex = d->rowAt(d->mapFromScene(mapToScene(viewPos)));
            }
            return d;
        }
    }

    if (rowIndex) {
        *rowIndex = -1;
    }

    return nullptr;
}

void SeerDataDisplayGraphicsView::mouseDoubleClickEvent (QMouseEvent* event) {

    int                 index   = -1;
    SeerDataDisplayItem* display = displayAt(event->pos(), &index);

    if (display && index >= 0 && event->button() == Qt::LeftButton) {

        const SeerDataDisplayItem::Row& r = display->row(index);

        if (r.pointer) {
            emit dereferenceRequested(display, r.path, r.address);
            event->accept();
            return;
        }

        if (r.aggregate) {
            display->toggleCollapsed(r.key);
            event->accept();
            return;
        }
    }

    QGraphicsView::mouseDoubleClickEvent(event);
}

void SeerDataDisplayGraphicsView::contextMenuEvent (QContextMenuEvent* event) {

    int                 index   = -1;
    SeerDataDisplayItem* display = displayAt(event->pos(), &index);

    auto escape = [](QString s) { return s.replace("&", "&&"); };

    QMenu menu(this);

    if (display) {

        // Make sure what we act on is selected.
        if (display->isSelected() == false) {
            _scene->clearSelection();
            display->setSelected(true);
        }

        QAction* derefAction      = nullptr;
        QAction* displayAction    = nullptr;
        QAction* toggleAction     = nullptr;
        QString  derefPath;
        QString  derefAddress;
        QString  displayPath;
        QString  toggleKey;

        if (index >= 0) {

            const SeerDataDisplayItem::Row& r = display->row(index);

            if (r.pointer) {
                derefPath    = r.path;
                derefAddress = r.address;
                derefAction  = menu.addAction(QString("Display %1").arg(escape(SeerDataDisplayItem::dereferenceExpression(r.path))));
            }

            if (r.name != "" && r.path != "" && r.name.startsWith('<') == false) {
                displayPath   = r.path;
                displayAction = menu.addAction(QString("Display %1").arg(escape(r.path)));
            }

            if (r.aggregate) {
                toggleKey    = r.key;
                toggleAction = menu.addAction(r.collapsed ? "Show details" : "Hide details");
            }

            if (menu.actions().isEmpty() == false) {
                menu.addSeparator();
            }
        }

        bool many        = _scene->selectedItems().size() > 1;
        bool anyEnabled  = false;
        bool anyDisabled = false;

        for (auto* item : _scene->selectedItems()) {
            if (auto* d = dynamic_cast<SeerDataDisplayItem*>(item)) {
                if (d->isDisplayDisabled()) {
                    anyDisabled = true;
                }else{
                    anyEnabled = true;
                }
            }
        }

        QAction* showAllAction   = menu.addAction("Show all details");
        QAction* hideAllAction   = menu.addAction("Hide all details");
        menu.addSeparator();
        QAction* disableAction   = anyEnabled  ? menu.addAction(many ? "Disable selected" : "Disable") : nullptr;
        QAction* enableAction    = anyDisabled ? menu.addAction(many ? "Enable selected"  : "Enable")  : nullptr;
        menu.addSeparator();
        QAction* undisplayAction = menu.addAction(many ? "Undisplay selected" : "Undisplay");

        showAllAction->setEnabled(display->isDisplayDisabled() == false);
        hideAllAction->setEnabled(display->isDisplayDisabled() == false);

        QAction* action = menu.exec(event->globalPos());

        if (action == nullptr) {
            return;
        }

        if (action == derefAction) {
            emit dereferenceRequested(display, derefPath, derefAddress);
        }else if (action == displayAction) {
            emit displayRequested(displayPath);
        }else if (action == toggleAction) {
            display->toggleCollapsed(toggleKey);
        }else if (action == showAllAction) {
            display->setAllCollapsed(false);
        }else if (action == hideAllAction) {
            display->setAllCollapsed(true);
        }else if (action != nullptr && action == disableAction) {
            setSelectedDisabled(true);
        }else if (action != nullptr && action == enableAction) {
            setSelectedDisabled(false);
        }else if (action == undisplayAction) {
            removeSelectedDisplays();
        }

        return;
    }

    // Background menu.
    QAction* refreshAction      = menu.addAction("Refresh displays");
    QAction* layoutAction       = menu.addAction("Layout graph");
    QAction* printAction        = menu.addAction("Print graph...");
    menu.addSeparator();
    QAction* editAction         = menu.addAction("Edit displays...");
    QAction* localsAction       = menu.addAction("Display local variables");
    QAction* argumentsAction    = menu.addAction("Display arguments");
    QAction* selectAllAction    = menu.addAction("Select all");
    QAction* undisplayAllAction = menu.addAction("Undisplay all");
    menu.addSeparator();
    QAction* zoomInAction       = menu.addAction("Zoom in");
    QAction* zoomOutAction      = menu.addAction("Zoom out");
    QAction* zoomResetAction    = menu.addAction("Reset zoom");

    bool empty = visibleDisplays().isEmpty();
    layoutAction->setEnabled(!empty);
    printAction->setEnabled(!empty);
    selectAllAction->setEnabled(!empty);
    undisplayAllAction->setEnabled(displays().isEmpty() == false);

    // Checked while shown. Unchecking removes the display.
    localsAction->setCheckable(true);
    localsAction->setChecked(findFrameDisplay(SeerDataDisplayItem::LocalsDisplay) != nullptr);
    argumentsAction->setCheckable(true);
    argumentsAction->setChecked(findFrameDisplay(SeerDataDisplayItem::ArgumentsDisplay) != nullptr);

    QAction* action = menu.exec(event->globalPos());

    if (action == nullptr) {
        return;
    }

    if (action == refreshAction) {
        emit refreshRequested();
    }else if (action == layoutAction) {
        layoutGraph();
    }else if (action == printAction) {
        printGraph();
    }else if (action == editAction) {
        emit editDisplaysRequested();
    }else if (action == localsAction) {
        emit frameDisplayToggled(SeerDataDisplayItem::LocalsDisplay);
    }else if (action == argumentsAction) {
        emit frameDisplayToggled(SeerDataDisplayItem::ArgumentsDisplay);
    }else if (action == selectAllAction) {
        for (auto* d : visibleDisplays()) {
            d->setSelected(true);
        }
    }else if (action == undisplayAllAction) {
        removeAllDisplays();
    }else if (action == zoomInAction) {
        zoomIn();
    }else if (action == zoomOutAction) {
        zoomOut();
    }else if (action == zoomResetAction) {
        zoomReset();
    }
}

void SeerDataDisplayGraphicsView::keyPressEvent (QKeyEvent* event) {

    if (event->key() == Qt::Key_Delete || event->key() == Qt::Key_Backspace) {
        removeSelectedDisplays();
        event->accept();
        return;
    }

    if (event->matches(QKeySequence::SelectAll)) {
        for (auto* d : visibleDisplays()) {
            d->setSelected(true);
        }
        event->accept();
        return;
    }

    QGraphicsView::keyPressEvent(event);
}

void SeerDataDisplayGraphicsView::drawBackground (QPainter* painter, const QRectF& rect) {

    QGraphicsView::drawBackground(painter, rect);

    // Skip the dots when zoomed out so far they'd blur together.
    if (kGrid * transform().m11() < 5.0) {
        return;
    }

    qreal left = qFloor(rect.left() / kGrid) * kGrid;
    qreal top  = qFloor(rect.top()  / kGrid) * kGrid;

    QVector<QPointF> dots;
    dots.reserve(int((rect.width() / kGrid + 2) * (rect.height() / kGrid + 2)));

    for (qreal y=top; y<=rect.bottom(); y+=kGrid) {
        for (qreal x=left; x<=rect.right(); x+=kGrid) {
            dots.append(QPointF(x, y));
        }
    }

    QPen pen(SeerDataDisplayColors::colors().grid, 2);
    pen.setCosmetic(true);
    pen.setCapStyle(Qt::RoundCap);

    painter->save();
    painter->setRenderHint(QPainter::Antialiasing, false);
    painter->setPen(pen);
    painter->drawPoints(dots.constData(), dots.size());
    painter->restore();
}

void SeerDataDisplayGraphicsView::wheelEvent (QWheelEvent* event) {

    if (event->modifiers() & Qt::ControlModifier) {

        if (event->angleDelta().y() > 0) {
            zoomIn();
        }else if (event->angleDelta().y() < 0) {
            zoomOut();
        }

        event->accept();
        return;
    }

    QGraphicsView::wheelEvent(event);
}

