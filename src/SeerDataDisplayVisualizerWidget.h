// SPDX-FileCopyrightText: 2026 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#pragma once

#include "SeerDataDisplayGraphicsView.h"
#include "SeerDataDisplayEditorDialog.h"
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
        void                varObjCreate                        (int expressionid, QString expression);
        void                varObjDelete                        (int expressionid, QString objname);
        void                listStackVariableNames              (int expressionid);
        void                listStackVariables                  (int expressionid);

    public slots:
        void                handleText                          (const QString& text);
        void                handleSessionTerminated             ();

    protected slots:
        void                handleExpressionLineEdit            (QString expression);
        void                handleUndisplayButton               ();
        void                handleUndisplayAllButton            ();
        void                handleRefreshButton                 ();
        void                handleLayoutButton                  ();
        void                handleDisplaysButton                ();
        void                handleHelpButton                    ();
        void                handleDereference                   (SeerDataDisplayItem* display, QString path, QString address);
        void                handleDisplayRequested              (QString expression);
        void                handleDisplaysEnabled               (QList<SeerDataDisplayItem*> displays);
        void                handleFrameDisplayToggled           (SeerDataDisplayItem::Kind kind);
        void                handleThemeChanged                  ();

    protected:
        void                addDisplay                          (const QString& expression, SeerDataDisplayItem* from, const QString& fromPath, const QString& address);
        void                evaluate                            (SeerDataDisplayItem* display, bool place, SeerDataDisplayItem* from, const QString& fromPath);
        void                aliasFound                          (SeerDataDisplayItem* from, const QString& fromPath, SeerDataDisplayItem* existing, const QString& type);
        void                requestDone                         ();
        bool                inOtherScope                        (const SeerDataDisplayItem* display) const;
        void                writeSettings                       ();
        void                readSettings                        ();
        void                resizeEvent                         (QResizeEvent* event);

    private:
        enum RequestKind {
            Value,                                              // Evaluating "expression".
            Address,                                            // Evaluating "&(expression)".
            Type,                                               // A varobj for the display's type.
            Dereference,                                        // A varobj for "*pointer"'s type, before picking an existing display.
            Scope,                                              // Evaluating "$pc", for the function the display is created in.
            Locals,                                             // Listing the frame's locals, to see if the display uses any.
            CurrentScope                                        // Evaluating "$pc", for the function we're stopped in.
        };

        struct Request {
            RequestKind                     kind      = Value;
            QPointer<SeerDataDisplayItem>    display;
            bool                            place     = false;  // Place the display once its size is known.
            QPointer<SeerDataDisplayItem>    from;
            QString                         fromPath;
            QString                         expression;         // Dereference: the "*pointer" expression.
            QString                         address;            // Dereference: the pointer's value.
        };

        QHash<int,Request>                      _requests;
        QPointer<SeerDataDisplayEditorDialog>   _editor;
        QString                                 _currentFunction;   // The function we're stopped in.
};

