// SPDX-FileCopyrightText: 2021 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#pragma once

#include "SeerArray3DWidget.h"
#include <QtWidgets/QWidget>
#include "ui_SeerArray3DVisualizerWidget.h"

class SeerArray3DVisualizerWidget : public QWidget, protected Ui::SeerArray3DVisualizerWidgetForm {

    Q_OBJECT

    public:
        enum Axis {
            XAxis = SeerArray3DWidget::XAxis,
            YAxis = SeerArray3DWidget::YAxis,
            ZAxis = SeerArray3DWidget::ZAxis
        };

        explicit SeerArray3DVisualizerWidget (QWidget* parent = 0);
       ~SeerArray3DVisualizerWidget ();

        void                setVariableName                     (int axis, const QString& name);
        QString             variableName                        (int axis) const;
        void                setVariableAddress                  (int axis, const QString& address);
        QString             variableAddress                     (int axis) const;
        void                setVariableLength                   (int axis, const QString& length);
        QString             variableLength                      (int axis) const;
        void                setVariableOffset                   (int axis, const QString& offset);
        QString             variableOffset                      (int axis) const;
        void                setVariableStride                   (int axis, const QString& stride);
        QString             variableStride                      (int axis) const;

    signals:
        void                evaluateVariableExpression          (int expressionid, QString expression);
        void                evaluateMemoryExpression            (int expressionid, QString address, int count);

    public slots:
        void                handleText                          (const QString& text);

    protected slots:
        void                handleHelpButton                    ();
        void                handleDataChanged                   ();
        void                handleSplitterMoved                 (int pos, int index);
        void                handleTitleLineEdit                 ();
        void                handleStyleComboBox                 (int index);
        void                handleLayoutComboBox                (int index);
        void                handleGridOrderComboBox             (int index);
        void                handleColorMapComboBox              (int index);
        void                handleContoursComboBox              (int index);
        void                handleContourLevelsSpinBox          (int value);
        void                handleDropLinesCheckBox             ();
        void                handleProjectionsCheckBox           ();
        void                handleColorScaleCheckBox            ();
        void                handleViewComboBox                  (int index);
        void                handleResetViewButton               ();
        void                handleLayoutChanged                 (const QString& description);
        void                handleThemeChanged                  ();

    protected:
        void                writeSettings                       ();
        void                readSettings                        ();
        void                resizeEvent                         (QResizeEvent* event);

    private:
        // The widgets and gdb query ids for one axis.
        struct AxisRow {
            SeerHistoryLineEdit*    nameLineEdit;
            QLineEdit*              addressLineEdit;
            SeerHistoryLineEdit*    lengthLineEdit;
            SeerHistoryLineEdit*    offsetLineEdit;
            SeerHistoryLineEdit*    strideLineEdit;
            QComboBox*              formatComboBox;
            QToolButton*            refreshToolButton;
            int                     variableId;
            int                     memoryId;
            int                     lengthId;
            int                     offsetId;
            int                     strideId;
        };

        void                refresh                             (int axis);
        void                readMemory                          (int axis);
        void                applyOffsetAndStride                (int axis);
        void                handleNameEdit                      (int axis);
        void                handleLengthEdit                    (int axis);
        void                handleOffsetEdit                    (int axis);
        void                handleStrideEdit                    (int axis);
        void                handleFormatChanged                 (int axis, int index);
        void                updateWindowTitle                   ();
        void                updateStyleControls                 ();
        bool                isDarkTheme                         () const;

        AxisRow             _rows[SeerArray3DWidget::AxisCount];
};

