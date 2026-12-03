// SPDX-FileCopyrightText: 2026 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#pragma once

#include "SeerDataDisplayGraphicsView.h"
#include <QtWidgets/QWidget>
#include <QtCore/QPointer>
#include <QtCore/QHash>
#include "ui_SeerDataDisplayVisualizerWidget.h"

//
// A DDD (GNU Data Display Debugger) style "Data Window".
//
// Each expression becomes a display box. Double-clicking a pointer creates a
// dependent display of what it points to, connected with an arrow. Displays
// are refreshed at each stopping point and changed values are highlighted.
//
class SeerDataDisplayVisualizerWidget : public QWidget, protected Ui::SeerDataDisplayVisualizerWidgetForm {

    Q_OBJECT

    public:
        explicit SeerDataDisplayVisualizerWidget (QWidget* parent = 0);
       ~SeerDataDisplayVisualizerWidget ();

        void                setVariableName                     (const QString& name);
        QString             variableName                        () const;

    signals:
        void                evaluateVariableExpression          (int expressionid, QString expression);

    public slots:
        void                handleText                          (const QString& text);

    protected slots:
        void                handleExpressionLineEdit            (QString expression);
        void                handleUndisplayButton               ();
        void                handleUndisplayAllButton            ();
        void                handleRefreshButton                 ();
        void                handleLayoutButton                  ();
        void                handleHelpButton                    ();
        void                handleDereference                   (SeerDataDisplayItem* display, QString path, QString address);
        void                handleDisplayRequested              (QString expression);
        void                handleThemeChanged                  ();

    protected:
        void                addDisplay                          (const QString& expression, SeerDataDisplayItem* from, const QString& fromPath, const QString& address);
        void                evaluate                            (SeerDataDisplayItem* display, bool place, SeerDataDisplayItem* from, const QString& fromPath);
        void                writeSettings                       ();
        void                readSettings                        ();
        void                resizeEvent                         (QResizeEvent* event);

    private:
        struct Request {
            QPointer<SeerDataDisplayItem>    display;
            bool                            isAddress = false;  // Evaluating "&(expression)".
            bool                            place     = false;  // Place the display once its size is known.
            QPointer<SeerDataDisplayItem>    from;
            QString                         fromPath;
        };

        QHash<int,Request>  _requests;
};

