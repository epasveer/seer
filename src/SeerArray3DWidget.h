// SPDX-FileCopyrightText: 2021 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#pragma once

#include "SeerArrayWidget.h"
#include <QtWidgets/QTableWidget>
#include <QtCore/QByteArray>
#include <QtCore/QVector>
#include <QtCore/QString>

//
// A table that shows the values of three arrays, one column each for the
// X, Y, and Z axes. The columns are fixed; an axis with no data shows an
// empty column. The decoded values are available for plotting.
//
// The data storage and array modes are shared with SeerArrayWidget.
//

class SeerArray3DWidget: public QTableWidget {

    Q_OBJECT

    public:
        enum Axis {
            XAxis   = 0,
            YAxis   = 1,
            ZAxis   = 2,
            AxisCount = 3
        };

        SeerArray3DWidget(QWidget* parent = 0);
       ~SeerArray3DWidget();

        static QString              axisName                (int axis);

        // RAII guard: coalesces a burst of property changes into a single
        // rebuild. While a guard is alive create() is deferred; the single
        // rebuild happens when it goes out of scope. Nesting is supported.
        class BulkUpdate {
            public:
                explicit BulkUpdate     (SeerArray3DWidget* widget);
                               ~BulkUpdate ();
                                BulkUpdate (const BulkUpdate&) = delete;
                BulkUpdate&     operator= (const BulkUpdate&) = delete;
            private:
                SeerArray3DWidget*      _widget;
        };

        const QString&              label                   (int axis) const;
        void                        setAddressOffset        (int axis, unsigned long offset);
        unsigned long               addressOffset           (int axis) const;
        void                        setAddressStride        (int axis, unsigned long stride);
        unsigned long               addressStride           (int axis) const;
        unsigned long               size                    (int axis) const;
        unsigned long               elementSize             (int axis) const;

        void                        setArrayMode            (int axis, SeerArrayWidget::ArrayMode arrayMode);
        SeerArrayWidget::ArrayMode  arrayMode               (int axis) const;
        const QVector<double>&      arrayValues             (int axis) const;

        void                        setData                 (int axis, const QString& label, SeerArrayWidget::DataStorage* pData);

    signals:
        void                        dataChanged             ();

    private:
        struct AxisData {
            QString                     label;
            SeerArrayWidget::DataStorage* data          = 0;
            unsigned long               addressOffset   = 0;
            unsigned long               addressStride   = 1;
            SeerArrayWidget::ArrayMode  arrayMode       = SeerArrayWidget::UnknownArrayMode;
            QVector<double>             values;
        };

        void                        create                  ();
        void                        beginBulkUpdate         ();
        void                        endBulkUpdate           ();
        bool                        validAxis               (int axis) const;

        int                         _bulkUpdateDepth;
        bool                        _createPending;
        AxisData                    _axes[AxisCount];
};

