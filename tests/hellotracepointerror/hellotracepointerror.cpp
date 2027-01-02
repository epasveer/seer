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
#include <QtCore/QElapsedTimer>
#include <QtCore/QFile>
#include <QtCore/QProcess>
#include <QtCore/QTemporaryDir>
#include <QtCore/QThread>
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

static bool waitForLoggedCommand (const QString& path, const QString& expected) {

    QElapsedTimer timer;
    timer.start();

    while (timer.elapsed() < 2000) {
        QFile file(path);
        if (file.open(QIODevice::ReadOnly) && QString::fromUtf8(file.readAll()).contains(expected)) {
            return true;
        }
        QCoreApplication::processEvents();
        QThread::msleep(10);
    }

    return false;
}

int main (int argc, char* argv[]) {

    // Act as the fake gdb: log every command until Seer closes stdin.
    if (argc == 3 && qstrcmp(argv[1], "--fake-gdb") == 0) {
        QFile in;
        QFile log(argv[2]);
        if (in.open(stdin, QIODevice::ReadOnly) && log.open(QIODevice::WriteOnly | QIODevice::Append)) {
            while (true) {
                QByteArray line = in.readLine();
                if (line.isEmpty()) {
                    break;
                }
                log.write(line);
                log.flush();
            }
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

    QTemporaryDir tempDir;
    if (tempDir.isValid() == false) {
        std::cout << "  FAIL temp dir not created" << std::endl;
        std::_Exit(2);
    }
    QString commandsPath = tempDir.filePath("gdb-commands.txt");

    QProcess* fakeGdb = widget->gdbProcess();
    fakeGdb->start(QCoreApplication::applicationFilePath(), QStringList() << "--fake-gdb" << commandsPath);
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
    check("unknown symbol error text", messageText(messages, 0), "\"No symbol \"foo\" in current context.\"");
    check("tracepoint error shown on status bar", window.statusBar()->currentMessage(), "No symbol \"foo\" in current context.");

    messages->clear();
    id = Seer::createID() + 1;
    widget->handleGdbTracepointInsert("-a -c \"x == )\" --source t.c --line 2", QStringList(), 0);
    widget->gdbMonitor()->handleTextOutput(QString("%1^error,msg=\"A syntax error in expression, near `)'.\"").arg(id));
    QCoreApplication::processEvents();

    check("syntax error is shown once", QString::number(messages->topLevelItemCount()), "1");
    check("syntax error text", messageText(messages, 0), "\"A syntax error in expression, near `)'.\"");

    messages->clear();
    widget->gdbMonitor()->handleTextOutput("^error,msg=\"No registers.\"");
    QCoreApplication::processEvents();

    check("state error is filtered", QString::number(messages->topLevelItemCount()), "0");

    messages->clear();
    widget->gdbMonitor()->handleTextOutput("^error,msg=\"No symbol \\\"disassembly\\\" in current context.\"");
    QCoreApplication::processEvents();

    check("un-id'd disassembly error is filtered", QString::number(messages->topLevelItemCount()), "0");

    messages->clear();
    widget->gdbMonitor()->handleTextOutput("1^error,msg=\"No symbol \\\"disassembly\\\" in current context.\"");
    QCoreApplication::processEvents();

    check("id'd disassembly error is filtered", QString::number(messages->topLevelItemCount()), "0");

    messages->clear();
    widget->gdbMonitor()->handleTextOutput("1^error,msg=\"No symbol table is loaded.  Use the \\\"file\\\" command.\"");
    QCoreApplication::processEvents();

    check("id'd no symbol table error is filtered", QString::number(messages->topLevelItemCount()), "0");

    messages->clear();
    widget->gdbMonitor()->handleTextOutput("^error,msg=\"No symbol table is loaded.  Use the \\\"file\\\" command.\"");
    QCoreApplication::processEvents();

    check("un-id'd no symbol table error is shown", QString::number(messages->topLevelItemCount()), "1");

    messages->clear();
    widget->gdbMonitor()->handleTextOutput("1^error,msg=\"No symbol 'foo' in current context\"");
    QCoreApplication::processEvents();

    check("id'd Rust unknown symbol error is filtered", QString::number(messages->topLevelItemCount()), "0");

    // The disassembly flavor command must have an id. Otherwise its error isn't filtered.
    id = Seer::createID() + 1;
    widget->handleGdbAssemblyDisassemblyFlavor();

    check("disassembly flavor command has an id", waitForLoggedCommand(commandsPath, QString("%1-gdb-set disassembly-flavor").arg(id)) ? "yes" : "no", "yes");

    messages->clear();
    widget->handleGdbBreakpointCondition("2", "s == \"foo\"");
    widget->gdbMonitor()->handleTextOutput("^error,msg=\"No symbol \\\"foo\\\" in current context.\"");
    QCoreApplication::processEvents();

    check("breakpoint condition command escapes quotes", waitForLoggedCommand(commandsPath, "-break-condition 2 \"s == \\\"foo\\\"\"") ? "yes" : "no", "yes");
    check("breakpoint condition error is shown once", QString::number(messages->topLevelItemCount()), "1");
    check("breakpoint condition error text", messageText(messages, 0), "\"No symbol \"foo\" in current context.\"");

    messages->clear();
    widget->handleGdbBreakpointInsert("-c \"foo == 1\" --source t.c --line 2");
    widget->gdbMonitor()->handleTextOutput("^error,msg=\"No symbol \\\"foo\\\" in current context.\"");
    QCoreApplication::processEvents();

    check("breakpoint insert error is shown once", QString::number(messages->topLevelItemCount()), "1");
    check("breakpoint insert error text", messageText(messages, 0), "\"No symbol \"foo\" in current context.\"");

    messages->clear();
    widget->handleGdbPrintpointInsert("printf", "printf", "stdout", "foo");
    widget->gdbMonitor()->handleTextOutput("^error,msg=\"No symbol \\\"foo\\\" in current context.\"");
    QCoreApplication::processEvents();

    check("printpoint insert error is shown once", QString::number(messages->topLevelItemCount()), "1");
    check("printpoint insert error text", messageText(messages, 0), "\"No symbol \"foo\" in current context.\"");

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
    check("trace status is asked after an insert", waitForLoggedCommand(commandsPath, "-trace-status") ? "yes" : "no", "yes");

    widget->gdbMonitor()->handleTextOutput("^done,supported=\"0\"");
    QCoreApplication::processEvents();

    check("unsupported target warning is shown once", QString::number(messages->topLevelItemCount()), "1");
    check("unsupported target warning text", messageText(messages, 0), "Tracepoint 1 was created, but this target doesn't support tracing. Use gdbserver and Connect mode.");
    check("unsupported target warning on status bar", window.statusBar()->currentMessage(), messageText(messages, 0));

    widget->gdbMonitor()->handleTextOutput("^done,supported=\"0\"");
    QCoreApplication::processEvents();

    check("later trace status doesn't warn again", QString::number(messages->topLevelItemCount()), "1");

    messages->clear();
    for (const char* number : {"2", "3"}) {
        id = Seer::createID() + 1;
        widget->handleGdbTracepointInsert("-a --source t.c --line 2", QStringList(), 0);
        widget->gdbMonitor()->handleTextOutput(QString("%1^done,bkpt={number=\"%2\",type=\"tracepoint\"}").arg(id).arg(number));
        widget->gdbMonitor()->handleTextOutput("^done,supported=\"0\"");
        QCoreApplication::processEvents();
    }

    check("each new tracepoint is warned about", QString::number(messages->topLevelItemCount()), "2");

    messages->clear();
    id = Seer::createID() + 1;
    widget->handleGdbTracepointInsert("-a --source t.c --line 2", QStringList(), 0);
    widget->gdbMonitor()->handleTextOutput(QString("%1^done,bkpt={number=\"4\",type=\"tracepoint\"}").arg(id));
    widget->gdbMonitor()->handleTextOutput("^done,supported=\"1\",running=\"0\"");
    QCoreApplication::processEvents();

    check("supported target has no warning", QString::number(messages->topLevelItemCount()), "0");

    // Skip Qt teardown of the fake gdb process.
    std::_Exit(g_failures == 0 ? 0 : 1);
}
