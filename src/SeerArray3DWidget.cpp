// SPDX-FileCopyrightText: 2021 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#include "SeerArray3DWidget.h"
#include <QtWidgets/QHeaderView>
#include <QtCore/QDebug>
#include <algorithm>
#include <cstring>
#include <cstdint>

//
// Decode one element of the given mode. memcpy avoids unaligned access.
//
template <typename T>
static double decodeAs (const QByteArray& element, QString& text) {

    T v;
    std::memcpy(&v, element.constData(), sizeof(T));

    text = QString::number(v);

    return static_cast<double>(v);
}

static double decodeElement (const QByteArray& element, SeerArrayWidget::ArrayMode mode, QString& text) {

    switch (mode) {
        case SeerArrayWidget::Int16ArrayMode:   return decodeAs<int16_t>(element, text);
        case SeerArrayWidget::UInt16ArrayMode:  return decodeAs<uint16_t>(element, text);
        case SeerArrayWidget::Int32ArrayMode:   return decodeAs<int32_t>(element, text);
        case SeerArrayWidget::UInt32ArrayMode:  return decodeAs<uint32_t>(element, text);
        case SeerArrayWidget::Int64ArrayMode:   return decodeAs<qint64>(element, text);
        case SeerArrayWidget::UInt64ArrayMode:  return decodeAs<quint64>(element, text);
        case SeerArrayWidget::Float32ArrayMode: return decodeAs<float>(element, text);
        case SeerArrayWidget::Float64ArrayMode: return decodeAs<double>(element, text);
        default:
            break;
    }

    qWarning() << "Unknown data type.";

    text = "";

    return 0.0;
}

static unsigned long modeElementSize (SeerArrayWidget::ArrayMode mode) {

    switch (mode) {
        case SeerArrayWidget::Int16ArrayMode:
        case SeerArrayWidget::UInt16ArrayMode:  return 2;
        case SeerArrayWidget::Int32ArrayMode:
        case SeerArrayWidget::UInt32ArrayMode:
        case SeerArrayWidget::Float32ArrayMode: return 4;
        case SeerArrayWidget::Int64ArrayMode:
        case SeerArrayWidget::UInt64ArrayMode:
        case SeerArrayWidget::Float64ArrayMode: return 8;
        default:
            break;
    }

    return 0;
}

SeerArray3DWidget::SeerArray3DWidget(QWidget* parent) : QTableWidget(parent) {

    QFont font;
    font.setFamily("monospace [Consolas]");
    font.setFixedPitch(true);
    font.setStyleHint(QFont::TypeWriter);

    setFont(font);
    setFocusPolicy(Qt::StrongFocus);
    setEditTriggers(QAbstractItemView::NoEditTriggers);

    horizontalHeader()->setDefaultAlignment(Qt::AlignRight);
    horizontalHeader()->setSectionResizeMode(QHeaderView::Stretch);

    _bulkUpdateDepth = 0;
    _createPending   = false;

    create();
}

SeerArray3DWidget::~SeerArray3DWidget() {

    for (int a=0; a<AxisCount; a++) {
        delete _axes[a].data;
    }
}

QString SeerArray3DWidget::axisName (int axis) {

    switch (axis) {
        case XAxis: return "X";
        case YAxis: return "Y";
        case ZAxis: return "Z";
        default:
            break;
    }

    return "?";
}

bool SeerArray3DWidget::validAxis (int axis) const {

    if (axis < 0 || axis >= AxisCount) {
        qWarning() << "Invalid axis" << axis;
        return false;
    }

    return true;
}

const QString& SeerArray3DWidget::label (int axis) const {

    static const QString empty;

    if (validAxis(axis) == false) {
        return empty;
    }

    return _axes[axis].label;
}

void SeerArray3DWidget::setAddressOffset (int axis, unsigned long offset) {

    if (validAxis(axis) == false) {
        return;
    }

    _axes[axis].addressOffset = offset;

    create();
}

unsigned long SeerArray3DWidget::addressOffset (int axis) const {

    if (validAxis(axis) == false) {
        return 0;
    }

    return _axes[axis].addressOffset;
}

void SeerArray3DWidget::setAddressStride (int axis, unsigned long stride) {

    if (validAxis(axis) == false) {
        return;
    }

    if (stride < 1) {
        qWarning() << "Stride is not valid." << stride;
        stride = 1;
    }

    _axes[axis].addressStride = stride;

    create();
}

unsigned long SeerArray3DWidget::addressStride (int axis) const {

    if (validAxis(axis) == false) {
        return 1;
    }

    return _axes[axis].addressStride;
}

unsigned long SeerArray3DWidget::size (int axis) const {

    if (validAxis(axis) == false) {
        return 0;
    }

    if (_axes[axis].data) {
        return _axes[axis].data->size();
    }

    return 0;
}

unsigned long SeerArray3DWidget::elementSize (int axis) const {

    if (validAxis(axis) == false) {
        return 0;
    }

    return modeElementSize(_axes[axis].arrayMode);
}

void SeerArray3DWidget::setArrayMode (int axis, SeerArrayWidget::ArrayMode arrayMode) {

    if (validAxis(axis) == false) {
        return;
    }

    _axes[axis].arrayMode = arrayMode;

    create();
}

SeerArrayWidget::ArrayMode SeerArray3DWidget::arrayMode (int axis) const {

    if (validAxis(axis) == false) {
        return SeerArrayWidget::UnknownArrayMode;
    }

    return _axes[axis].arrayMode;
}

const QVector<double>& SeerArray3DWidget::arrayValues (int axis) const {

    static const QVector<double> empty;

    if (validAxis(axis) == false) {
        return empty;
    }

    return _axes[axis].values;
}

void SeerArray3DWidget::setData (int axis, const QString& label, SeerArrayWidget::DataStorage* pData) {

    if (validAxis(axis) == false) {
        delete pData;
        return;
    }

    delete _axes[axis].data;

    _axes[axis].label = label;
    _axes[axis].data  = pData;

    create();
}

void SeerArray3DWidget::create () {

    // Coalesce a burst of property changes. See BulkUpdate.
    if (_bulkUpdateDepth > 0) {
        _createPending = true;
        return;
    }

    // Decode each axis' values.
    int rows = 0;

    for (int a=0; a<AxisCount; a++) {

        AxisData& ad = _axes[a];

        ad.values.resize(0);

        unsigned long esize = modeElementSize(ad.arrayMode);

        if (ad.data == 0 || esize < 1) {
            continue;
        }

        int datasize = ad.data->size();

        for (unsigned long i=esize*ad.addressOffset; i+esize<=(unsigned long)datasize; i+=esize*ad.addressStride) {

            QString text;

            ad.values.push_back(decodeElement(ad.data->getData(i, esize), ad.arrayMode, text));
        }

        rows = std::max(rows, (int)ad.values.size());
    }

    // Rebuild the table. Three fixed columns: X, Y, and Z.
    setUpdatesEnabled(false);

    clear();
    setRowCount(rows);
    setColumnCount(AxisCount);

    for (int a=0; a<AxisCount; a++) {

        const AxisData& ad = _axes[a];

        QString header = axisName(a);

        if (ad.data) {
            header += QString(" %1:%2:%3").arg(ad.label).arg(ad.addressOffset).arg(ad.addressStride);
        }

        setHorizontalHeaderItem(a, new QTableWidgetItem(header));

        for (int r=0; r<ad.values.size(); r++) {

            QTableWidgetItem* item = new QTableWidgetItem(QString::number(ad.values[r]));
            item->setTextAlignment(Qt::AlignRight|Qt::AlignVCenter);

            setItem(r, a, item);
        }
    }

    for (int r=0; r<rows; r++) {

        QTableWidgetItem* rowHeaderitem = new QTableWidgetItem(QString::number(r));
        rowHeaderitem->setTextAlignment(Qt::AlignRight|Qt::AlignVCenter);

        setVerticalHeaderItem(r, rowHeaderitem);
    }

    setUpdatesEnabled(true);

    emit dataChanged();
}

void SeerArray3DWidget::beginBulkUpdate () {

    _bulkUpdateDepth++;
}

void SeerArray3DWidget::endBulkUpdate () {

    if (_bulkUpdateDepth > 0) {
        _bulkUpdateDepth--;
    }

    if (_bulkUpdateDepth == 0 && _createPending) {
        _createPending = false;
        create();
    }
}

SeerArray3DWidget::BulkUpdate::BulkUpdate (SeerArray3DWidget* widget) : _widget(widget) {
    _widget->beginBulkUpdate();
}

SeerArray3DWidget::BulkUpdate::~BulkUpdate () {
    _widget->endBulkUpdate();
}

