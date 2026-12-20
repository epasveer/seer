// SPDX-FileCopyrightText: 2026 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#pragma once

#include "SeerConsoleWidget.h"
#include "SeerGdbLogWidget.h"
#include "SeerSeerLogWidget.h"
#include "SeerMessagesBrowserWidget.h"
#include "SeerBreakpointsBrowserWidget.h"
#include "SeerWatchpointsBrowserWidget.h"
#include "SeerCatchpointsBrowserWidget.h"
#include "SeerPrintpointsBrowserWidget.h"
#include "SeerTracepointsBrowserWidget.h"
#include "SeerTracepointOutputBrowserWidget.h"
#include "SeerCheckpointsBrowserWidget.h"
#include <QtWidgets/QWidget>
#include <QtWidgets/QTabWidget>

#include "ui_SeerCommandLogsWidget.h"

class SeerCommandLogsWidget : public QWidget, protected Ui::SeerCommandLogsWidgetForm {

    Q_OBJECT

    public:
        explicit SeerCommandLogsWidget (QWidget* parent = 0);
        ~SeerCommandLogsWidget ();

        SeerMessagesBrowserWidget*          messagesBrowser                 ();
        SeerBreakpointsBrowserWidget*       breakpointsBrowser              ();
        SeerWatchpointsBrowserWidget*       watchpointsBrowser              ();
        SeerCatchpointsBrowserWidget*       catchpointsBrowser              ();
        SeerPrintpointsBrowserWidget*       printpointsBrowser              ();
        SeerTracepointsBrowserWidget*       tracepointsBrowser              ();
        SeerTracepointOutputBrowserWidget*  tracepointOutputBrowser         ();
        SeerCheckpointsBrowserWidget*       checkpointsBrowser              ();
        SeerGdbLogWidget*                   gdbOutputLog                    ();
        SeerSeerLogWidget*                  seerOutputLog                   ();

        void                                createConsole                   ();
        void                                deleteConsole                   ();
        void                                reattachConsole                 ();
        SeerConsoleWidget*                  console                         ();
        void                                setConsoleMode                  (const QString& mode);
        QString                             consoleMode                     () const;
        void                                setConsoleScrollLines           (int count);
        int                                 consoleScrollLines              () const;

        void                                setManualCommands               (const QStringList& commands);
        QStringList                         manualCommands                  (int count) const;
        void                                setRememberManualCommandCount   (int count);
        int                                 rememberManualCommandCount      () const;
        void                                clearManualCommandHistory       ();
        QDetachTabWidget*                   logsTabWidgetInstance           ();

    protected slots:
        void                                handleLogsTabMoved              (int to, int from);
        void                                handleLogsTabChanged            (int index);
        void                                handleRaiseMessageTab           ();
        void                                handleConsoleModeChanged        ();
        void                                handleConsoleNewTextAdded       ();
        void                                handleConsoleNewTextViewed      ();
        void                                handleManualCommandExecute      ();
        void                                handleManualCommandChanged      ();
        void                                handleLogOutputChanged          ();
        void                                handleGdbLoadBreakpoints        ();
        void                                handleGdbSaveBreakpoints        ();
        void                                handleHelpToolButtonClicked     ();
        void                                handleMacroToolButtonClicked    (QAbstractButton* button);
        void                                handleAboutToQuit               ();
        void                                handleTabsContextMenuButtonClicked      ();

    signals:
        void                                executeGdbCommand               (QString command);
        void                                refreshBreakpointsList          ();

    protected:
        void                                writeSettings                   ();
        void                                readSettings                    ();
        void                                writeHistorySettings            ();
        void                                readHistorySettings             ();
        void                                writeLogSettings                ();
        void                                readLogSettings                 ();

    private:
        SeerConsoleWidget*                  _consoleWidget;
        int                                 _consoleIndex;
        QString                             _consoleMode;
        int                                 _consoleScrollLines;
        int                                 _rememberManualCommandCount;
        bool                                _aboutToQuit;

        SeerMessagesBrowserWidget*          _messagesBrowserWidget;
        SeerBreakpointsBrowserWidget*       _breakpointsBrowserWidget;
        SeerWatchpointsBrowserWidget*       _watchpointsBrowserWidget;
        SeerCatchpointsBrowserWidget*       _catchpointsBrowserWidget;
        SeerPrintpointsBrowserWidget*       _printpointsBrowserWidget;
        SeerTracepointsBrowserWidget*       _tracepointsBrowserWidget;
        SeerTracepointOutputBrowserWidget*  _tracepointOutputBrowserWidget;
        SeerCheckpointsBrowserWidget*       _checkpointsBrowserWidget;
        SeerGdbLogWidget*                   _gdbOutputLog;
        SeerSeerLogWidget*                  _seerOutputLog;
};

class SeerCommandLogsEventFilter : public QObject {

    Q_OBJECT

    public:
        explicit SeerCommandLogsEventFilter(QTabWidget* tabWidget, QObject *parent = nullptr) : QObject(parent), _tabWidget(tabWidget) {}
       ~SeerCommandLogsEventFilter() = default;

    protected:
        bool                                            eventFilter                             (QObject *watched, QEvent *event) override;

    private:
        QTabWidget*                                     _tabWidget;
};

