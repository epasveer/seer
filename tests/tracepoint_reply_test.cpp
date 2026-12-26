// SPDX-FileCopyrightText: 2026 seer contributors
//
// SPDX-License-Identifier: GPL-3.0-or-later

// Regression test for tracepoint insert errors.
//
// gdb rejects a tracepoint with a bad condition with an id'd error reply.
// SeerGdbWidget::handleGdbTracepointReplies() must show that error once,
// including when SeerMainWindow's expression error filter would hide it.

#include "SeerMainWindow.h"
#include "SeerGdbWidget.h"
#include "SeerUtl.h"
#include <QtWidgets/QApplication>
#include <QtWidgets/QTreeWidget>
#include <QtCore/QFile>
#include <QtCore/QProcess>
#include <cstdlib>
#include <iostream>

static int g_failures = 0;

static void check (const char* name, const QString& got, const QString& expected) {

    if (got == expected) {
        std::cout << "  ok   " << name << std::endl;
    }else{
        g_failures++;
        std::cout << "  FAIL " << name << std::endl
                  << "       got      [" << got.toStdString() << "]" << std::endl
                  << "       expected [" << expected.toStdString() << "]" << std::endl;
    }
}

static QString messageText (QTreeWidget* messages, int row) {

    if (row >= messages->topLevelItemCount()) {
        return "";
    }

    return messages->topLevelItem(row)->text(2);
}

int main (int argc, char* argv[]) {

    // Act as the fake gdb: block until Seer closes stdin.
    if (argc == 2 && qstrcmp(argv[1], "--fake-gdb") == 0) {
        QFile in;
        if (in.open(stdin, QIODevice::ReadOnly)) {
            in.readAll();
        }
        return 0;
    }

    qputenv("QT_QPA_PLATFORM", "offscreen");
    QApplication app(argc, argv);

    SeerMainWindow window;
    SeerGdbWidget*  widget = window.findChild<SeerGdbWidget*>();
    QTreeWidget*    messages = window.findChild<QTreeWidget*>("messagesTreeWidget");

    if (widget == nullptr || messages == nullptr) {
        std::cout << "  FAIL main window widgets not found" << std::endl;
        std::_Exit(2);
    }

    QProcess* fakeGdb = widget->gdbProcess();
    fakeGdb->start(QCoreApplication::applicationFilePath(), QStringList() << "--fake-gdb");
    if (fakeGdb->waitForStarted(2000) == false) {
        std::cout << "  FAIL fake gdb did not start" << std::endl;
        std::_Exit(2);
    }

    widget->setExecutableLaunchMode("run");

    // The tracepoint insert uses the next id from Seer::createID().
    messages->clear();
    int id = Seer::createID() + 1;
    widget->handleGdbTracepointInsert("-a -c \"foo == 1\" --source t.c --line 2", QStringList() << "collect $args", 0);
    widget->gdbMonitor()->handleTextOutput(QString("%1^error,msg=\"No symbol \\\"foo\\\" in current context.\"").arg(id));
    QCoreApplication::processEvents();

    check("unknown symbol error is shown once", QString::number(messages->topLevelItemCount()), "1");
    check("unknown symbol error text", messageText(messages, 0), "No symbol \"foo\" in current context.");

    messages->clear();
    id = Seer::createID() + 1;
    widget->handleGdbTracepointInsert("-a -c \"x == )\" --source t.c --line 2", QStringList(), 0);
    widget->gdbMonitor()->handleTextOutput(QString("%1^error,msg=\"A syntax error in expression, near `)'.\"").arg(id));
    QCoreApplication::processEvents();

    check("syntax error is shown once", QString::number(messages->topLevelItemCount()), "1");
    check("syntax error text", messageText(messages, 0), "A syntax error in expression, near `)'.");

    messages->clear();
    id = Seer::createID() + 1;
    widget->handleGdbBreakpointCondition("2", "foo == 1");
    widget->gdbMonitor()->handleTextOutput(QString("%1^error,msg=\"No symbol \\\"foo\\\" in current context.\"").arg(id));
    QCoreApplication::processEvents();

    check("breakpoint condition error is shown once", QString::number(messages->topLevelItemCount()), "1");
    check("breakpoint condition error text", messageText(messages, 0), "No symbol \"foo\" in current context.");

    messages->clear();
    id = Seer::createID() + 1;
    widget->handleGdbTracepointInsert("-a --source missing.c --line 2", QStringList(), 0);
    widget->gdbMonitor()->handleTextOutput(QString("%1^error,msg=\"No source file named missing.c.\"").arg(id));
    QCoreApplication::processEvents();

    check("other insert error is shown once", QString::number(messages->topLevelItemCount()), "1");
    check("other insert error text", messageText(messages, 0), "\"No source file named missing.c.\"");

    messages->clear();
    id = Seer::createID() + 1;
    widget->handleGdbTracepointInsert("-a --source t.c --line 2", QStringList(), 0);
    widget->gdbMonitor()->handleTextOutput(QString("%1^done,bkpt={number=\"1\",type=\"tracepoint\"}").arg(id));
    QCoreApplication::processEvents();

    check("successful insert has no error", QString::number(messages->topLevelItemCount()), "0");

    // Skip Qt teardown of the fake gdb process.
    std::_Exit(g_failures == 0 ? 0 : 1);
}
