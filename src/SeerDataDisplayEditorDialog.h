// SPDX-FileCopyrightText: 2026 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#pragma once

#include <QtWidgets/QDialog>
#include <QtCore/QList>
#include <QtCore/QPointer>
#include "SeerDataDisplayGraphicsView.h"

class QTreeWidget;
class QPushButton;

//
// DDD's "Displays" dialog. Lists every display with its state, scope, and
// address. The selected displays can be enabled, disabled, or undisplayed,
// and new ones added. The selection follows the graph's, and the other way.
//
class SeerDataDisplayEditorDialog : public QDialog {

    Q_OBJECT

    public:
        explicit SeerDataDisplayEditorDialog (SeerDataDisplayGraphicsView* view, QWidget* parent = nullptr);
       ~SeerDataDisplayEditorDialog ();

    signals:
        void                        displayRequested            (QString expression);
        void                        frameDisplayToggled         (SeerDataDisplayItem::Kind kind);

    public slots:
        void                        refresh                     ();

    protected slots:
        void                        handleSelectionChanged      ();
        void                        handleSceneSelectionChanged ();
        void                        handleDisplayButton         ();
        void                        handleEnableButton          ();
        void                        handleDisableButton         ();
        void                        handleUndisplayButton       ();

    protected:
        void                        resizeEvent                 (QResizeEvent* event) override;

    private:
        void                        writeSettings               ();
        void                        readSettings                ();
        QList<SeerDataDisplayItem*> selectedDisplays            () const;
        void                        updateButtons               ();

        QPointer<SeerDataDisplayGraphicsView>   _view;
        QTreeWidget*                _tree;
        QPushButton*                _displayButton;
        QPushButton*                _localsButton;
        QPushButton*                _argumentsButton;
        QPushButton*                _enableButton;
        QPushButton*                _disableButton;
        QPushButton*                _undisplayButton;
        bool                        _syncing;
};

