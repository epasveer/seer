// SPDX-FileCopyrightText: 2021 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#pragma once

#include "SeerConsoleWidget.h"
#include "SeerEditorWidgetSource.h"
#include "SeerGdbLogWidget.h"
#include "SeerSeerLogWidget.h"
#include "SeerMessagesBrowserWidget.h"
#include "SeerBreakpointsBrowserWidget.h"
#include "SeerWatchpointsBrowserWidget.h"
#include "SeerCatchpointsBrowserWidget.h"
#include "SeerPrintpointsBrowserWidget.h"
#include "SeerTracepointsBrowserWidget.h"
#include "SeerCheckpointsBrowserWidget.h"
#include "SeerDataDisplayVisualizerWidget.h"
#include "GdbMonitor.h"
#include "SeerOpenOCDWidget.h"
#include <QtCore/QMap>
#include <QtCore/QPointer>
#include <QtCore/QProcess>
#include <QtCore/QVector>
#include <QtWidgets/QWidget>

#include "ui_SeerGdbWidget.h"

class SeerGdbWidget : public QWidget, protected Ui::SeerGdbWidgetForm {

    Q_OBJECT

    public:
        explicit SeerGdbWidget (QWidget* parent = 0);
       ~SeerGdbWidget ();

        GdbMonitor*                         gdbMonitor                                  ();
        QProcess*                           gdbProcess                                  ();

        void                                setExecutableName                           (const QString& executableName);
        const QString&                      executableName                              () const;

        void                                setExecutableSymbolName                     (const QString& executableSymbolName);
        const QString&                      executableSymbolName                        () const;

        void                                setNewExecutableFlag                        (bool flag);
        bool                                newExecutableFlag                           () const;

        void                                setExecutableArguments                      (const QString& executableArguments);
        const QString&                      executableArguments                         () const;

        void                                setExecutableWorkingDirectory               (const QString& executableWorkingDirectory);
        const QString&                      executableWorkingDirectory                  () const;

        void                                setExecutableBreakpointsFilename            (const QString& breakpointsFilename);
        const QString&                      executableBreakpointsFilename               () const;

        void                                setExecutableBreakpointFunctionName         (const QString& nameoraddress);
        const QString&                      executableBreakpointFunctionName            () const;

        void                                setExecutableBreakpointSourceName           (const QString& sourceFilenameAndLineno);
        const QString&                      executableBreakpointSourceName              () const;

        void                                setExecutableBreakpointFirstInstruction     (bool flag);
        bool                                executableBreakpointFirstInstruction        () const;

        void                                setExecutablePid                            (int pid);
        int                                 executablePid                               () const;

        int                                 gdbPid                                      () const;

        void                                setExecutableConnectHostPort                (const QString& connectHostPort);
        const QString&                      executableConnectHostPort                   () const;

        void                                setExecutableRRTraceDirectory               (const QString& rrTraceDirectory);
        const QString&                      executableRRTraceDirectory                  () const;

        void                                setExecutableCoreFilename                   (const QString& coreFilename);
        const QString&                      executableCoreFilename                      () const;

        void                                setExecutablePreGdbCommands                 (const QStringList& preGdbCommands);
        const QStringList&                  executablePreGdbCommands                    () const;

        void                                setExecutablePostGdbCommands                (const QStringList& postGdbCommands);
        const QStringList&                  executablePostGdbCommands                   () const;

        void                                setExecutableLaunchMode                     (const QString& launchMode);
        const QString&                      executableLaunchMode                        () const;
        const QString&                      executableBreakMode                         () const;

        // Gdb settings.
        void                                setGdbLauncher                              (const QString& launchProgram);
        QString                             gdbLauncher                                 () const;

        void                                setGdbProgram                               (const QString& program);
        QString                             gdbProgram                                  () const;

        void                                setGdbArguments                             (const QString& arguments);
        QString                             gdbArguments                                () const;

        void                                setGdbProgramOverride                       (const QString& program);
        QString                             gdbProgramOverride                          () const;

        void                                setGdbArgumentsOverride                     (const QString& arguments);
        QString                             gdbArgumentsOverride                        () const;

        void                                setGdbAsyncMode                             (bool flag);
        bool                                gdbAsyncMode                                () const;

        void                                setGdbNonStopMode                           (bool flag);
        bool                                gdbNonStopMode                              () const;

        void                                setGdbServerDebug                           (bool flag);
        bool                                gdbServerDebug                              () const;

        void                                setGdbHandleTerminatingException            (bool flag);
        bool                                gdbHandleTerminatingException               () const;

        void                                setGdbRandomizeStartAddress                 (bool flag);
        bool                                gdbRandomizeStartAddress                    () const;

        void                                setGdbEnablePrettyPrinting                  (bool flag);
        bool                                gdbEnablePrettyPrinting                     () const;

        void                                setGdbRemoteTargetType                      (const QString& type);
        QString                             gdbRemoteTargetType                         () const;

        void                                setGdbArchitectureType                      (const QString& type);
        QString                             gdbArchitectureType                         () const;

        void                                setGdbRecordMode                            (const QString& mode);
        QString                             gdbRecordMode                               () const;

        void                                setGdbRecordDirection                       (const QString& direction);
        QString                             gdbRecordDirection                          () const;

        SeerConsoleWidget*                  console                                     ();
        void                                setConsoleMode                              (const QString& mode);
        QString                             consoleMode                                 () const;
        void                                setConsoleScrollLines                       (int count);
        int                                 consoleScrollLines                          () const;
        void                                setRememberManualCommandCount               (int count);
        int                                 rememberManualCommandCount                  () const;
        void                                clearManualCommandHistory                   ();

        void                                setSourceAlternateDirectories               (const QStringList& alternateDirectories);
        const QStringList&                  sourceAlternateDirectories                  () const;

        void                                setSourceMiscFilePatterns                   (const QStringList& filePatterns);
        const QStringList&                  sourceMiscFilePatterns                      () const;

        void                                setSourceSourceFilePatterns                 (const QStringList& filePatterns);
        const QStringList&                  sourceSourceFilePatterns                    () const;

        void                                setSourceHeaderFilePatterns                 (const QStringList& filePatterns);
        const QStringList&                  sourceHeaderFilePatterns                    () const;

        void                                setSourceIgnoreFilePatterns                 (const QStringList& filePatterns);
        const QStringList&                  sourceIgnoreFilePatterns                    () const;

        void                                setAssemblyShowAssemblyTabOnStartupMode     (const QString& mode);
        QString                             assemblyShowAssemblyTabOnStartupMode        () const;

        void                                setAssemblyKeepAssemblyTabOnTop             (bool flag);
        bool                                assemblyKeepAssemblyTabOnTop                () const;

        void                                setAssemblyDisassemblyFlavor                (const QString& flavor);
        QString                             assemblyDisassemblyFlavor                   () const;

        void                                setAssemblySymbolDemagling                  (const QString& onoff);
        QString                             assemblySymbolDemagling                     () const;

        void                                setAssemblyShowAddressColumn                (bool flag);
        bool                                assemblyShowAddressColumn                   () const;

        void                                setAssemblyShowOffsetColumn                 (bool flag);
        bool                                assemblyShowOffsetColumn                    () const;

        void                                setAssemblyShowOpcodeColumn                 (bool flag);
        bool                                assemblyShowOpcodeColumn                    () const;

        void                                setAssemblyShowSourceLines                  (bool flag);
        bool                                assemblyShowSourceLines                     () const;

        void                                setAssemblyRegisterFormat                   (const QString& format);
        QString                             assemblyRegisterFormat                      () const;

        void                                setAssemblyDisassemblyMode                  (const QString& mode, int bytes);
        QString                             assemblyDisassemblyMode                     () const;
        int                                 assemblyDisassemblyBytes                    () const;

        // RR settings.
        void                                setRRProgram                                (const QString& program);
        QString                             rrProgram                                   () const;

        void                                setRRArguments                              (const QString& arguments);
        QString                             rrArguments                                 () const;

        void                                setRRGdbArguments                           (const QString& arguments);
        QString                             rrGdbArguments                              () const;

        // Editor manager.
        SeerEditorManagerWidget*            editorManager                               ();
        const SeerEditorManagerWidget*      editorManager                               () const;

        // Messages
        void                                addMessage                                  (const QString& message, QMessageBox::Icon messageType);

        // Settings
        void                                writeSettings                               ();
        void                                readSettings                                ();

        // Gdb
        bool                                isGdbRuning                                 () const;
        void                                restoreLaunchMode                           ();
        void                                saveLaunchMode                              ();
        bool                                hasBackupLaunchMode                         () const;
        void                                clearBackupLaunchMode                       ();
        const QString&                      backupLaunchMode                            () const;

        // OpenOCD
        // ::Main
        const QString&                      openocdExe                                  ();
        void                                setOpenocdExe                               (const QString& path);
        const QString&                      openocdOptions                              ();
        void                                setOpenocdOptions                           (const QString& options);
        // ::GDB Multiarch
        const QString&                      openocdGdbExe                               ();
        void                                setOpenocdGdbExe                            (const QString& path);
        const QString&                      openocdGdbPort                              ();
        void                                setOpenocdGdbPort                           (const QString& port);
        const QString&                      openocdTelnetPort                           ();
        void                                setOpenocdTelnetPort                        (const QString& port);
        const QString&                      openocdGdbCommand                           ();
        void                                setOpenocdGdbCommand                        (const QString& command);

        // ::Symbol Files
        void                                setSymbolFile                               (const QString& file);
        const QString&                      symbolFile                                  (void);
        void                                setLoadAddressEnabled                       (bool flag);
        bool                                loadAddressEnabled                          (void);
        void                                setLoadAddress                              (const QString& address);
        const QString&                      loadAddress                                 (void);
        void                                setSourcePath                               (const QString& path);
        const QString&                      sourcePath                                  (void);

        void                                handleGdbMultiarchOpenOCDExecutable         ();

        // Openocd Debug On Init: the whole sequence runs inside gdb via the '-debug-on-init' Python
        // MI command (resources/mi-python/MIDebugOnInit.py). These just track whether a run is in
        // progress.
        void                                setDebugOnInitFlag                          (bool flag);
        bool                                isDebugOnInit                               ();

    public slots:
        void                                handleText                                  (const QString& text);
        void                                handleManualCommandExecute                  (QString command);
        void                                handleGdbCommand                            (const QString& command, bool ignoreErrors=false);
        void                                handleGdbCommands                           (const QStringList& commands);
        void                                handleGdbMonitorCommand                     (int id, const QString& command);
        void                                handleGdbExit                               ();
        void                                handleGdbRunExecutable                      (const QString& breakMode, bool loadSessionBreakpoints);
        void                                handleGdbAttachExecutable                   (bool loadSessionBreakpoints);
        void                                handleGdbConnectExecutable                  (bool loadSessionBreakpoints);
        void                                handleGdbRRExecutable                       (bool loadSessionBreakpoints);
        void                                handleGdbCoreFileExecutable                 ();
        void                                handleGdbTerminateExecutable                (bool confirm=true);
        void                                handleGdbShutdown                           ();
        void                                handleGdbRunToLine                          (QString fullname, int lineno);
        void                                handleGdbRunToAddress                       (QString address);
        void                                handleGdbNext                               ();
        void                                handleGdbNexti                              ();
        void                                handleGdbStep                               ();
        void                                handleGdbStepi                              ();
        void                                handleGdbFinish                             ();
        void                                handleGdbContinue                           ();
        void                                handleGdbReverseNext                        ();
        void                                handleGdbReverseNexti                       ();
        void                                handleGdbReverseStep                        ();
        void                                handleGdbReverseStepi                       ();
        void                                handleGdbReverseFinish                      ();
        void                                handleGdbReverseContinue                    ();
        void                                handleGdbRecordStart                        ();
        void                                handleGdbRecordStop                         ();
        void                                handleGdbRecordForward                      ();
        void                                handleGdbRecordReverse                      ();
        void                                handleGdbRecordStartStopToggle              ();
        void                                handleGdbRecordDirectionToggle              ();
        void                                handleGdbInterrupt                          ();
        void                                handleGdbInterruptSIGINT                    ();
        void                                handleGdbInterruptSIGKILL                   ();
        void                                handleGdbInterruptSIGFPE                    ();
        void                                handleGdbInterruptSIGSEGV                   ();
        void                                handleGdbInterruptSIGUSR1                   ();
        void                                handleGdbInterruptSIGUSR2                   ();

        void                                handleGdbRunThreadGroup                     (QString threadGroup);
        void                                handleGdbStartThreadGroup                   (QString threadGroup);
        void                                handleGdbContinueThreadGroup                (QString threadGroup);
        void                                handleGdbInterruptThreadGroup               (QString threadGroup);
        void                                handleGdbNextThreadId                       (int threadid);
        void                                handleGdbStepThreadId                       (int threadid);
        void                                handleGdbFinishThreadId                     (int threadid);
        void                                handleGdbContinueThreadId                   (int threadid);
        void                                handleGdbInterruptThreadId                  (int threadid);

        void                                handleGdbExecutableSources                  ();
        void                                handleGdbExecutableFunctions                (int id, const QString& functionRegex);
        void                                handleGdbExecutableTypes                    (int id, const QString& typeRegex);
        void                                handleGdbExecutableVariables                (int id, const QString& variableNameRegex, const QString& variableTypeRegex);
        void                                handleGdbExecutableLibraries                ();
        void                                handleGdbExecutableName                     ();
        void                                handleGdbExecutableArguments                ();
        void                                handleGdbExecutableWorkingDirectory         ();
        void                                handleGdbExecutableLoadBreakpoints          ();
        void                                handleGdbExecutablePreCommands              ();
        void                                handleGdbExecutablePostCommands             ();
        void                                handleGdbExecutableRustPrinters             ();
        void                                handleGdbSessionLoadBreakpoints             ();
        void                                handleGdbSessionSaveBreakpoints             ();
        void                                handleGdbTerminalDeviceName                 ();
        void                                handleGdbStackListFrames                    ();
        void                                handleGdbStackSelectFrame                   (int frameno);
        void                                handleGdbStackListLocals                    ();
        void                                handleGdbStackListArguments                 ();
        void                                handleGdbStackListVariableNames             (int expressionid);
        void                                handleGdbStackListVariableValues            (int expressionid);
        void                                handleGdbGenericpointList                   ();
        void                                handleGdbBreakpointDelete                   (QString breakpoints);
        void                                handleGdbBreakpointEnable                   (QString breakpoints);
        void                                handleGdbBreakpointDisable                  (QString breakpoints);
        void                                handleGdbBreakpointInfo                     (int breakpointid, QString breakpoint);
        void                                handleGdbBreakpointsInsert                  (QString breakpoints);
        void                                handleGdbBreakpointInsert                   (QString breakpoint);
        void                                handleGdbBreakpointCondition                (QString breakpoint, QString condition);
        void                                handleGdbBreakpointIgnore                   (QString breakpoint, QString count);
        void                                handleGdbBreakpointCommand                  (QString breakpoint, QString commands);
        void                                handleGdbBreakpointCommands                 (QString breakpoint, QStringList commands);
        void                                handleGdbBreakpointReload                   (QStringList breakpointsText);
        void                                handleGdbWatchpointReload                   (QStringList watchpointsText);
        void                                handleGdbCatchpointReload                   (QStringList catchpointsText);
        void                                handleGdbWatchpointDelete                   (QString watchpoints);
        void                                handleGdbWatchpointEnable                   (QString watchpoints);
        void                                handleGdbWatchpointDisable                  (QString watchpoints);
        void                                handleGdbWatchpointInsert                   (QString watchpoint);
        void                                handleGdbCatchpointDelete                   (QString catchpoints);
        void                                handleGdbCatchpointEnable                   (QString catchpoints);
        void                                handleGdbCatchpointDisable                  (QString catchpoints);
        void                                handleGdbCatchpointInsert                   (QString catchpoint);
        void                                handleGdbPrintpointDelete                   (QString breakpoints);
        void                                handleGdbPrintpointEnable                   (QString breakpoints);
        void                                handleGdbPrintpointDisable                  (QString breakpoints);
        void                                handleGdbPrintpointInsert                   (QString type, QString function, QString channel, QString parameters);
        void                                handleGdbTracepointInsert                   (QString parameters, QStringList actions, int passcount);
        void                                handleGdbTracepointPasscount                (QString tracepoint, int count);
        void                                handleGdbTracepointReplies                  (const QString& text);
        void                                handleGdbErrorWhileRunning                  (const QString& text);
        void                                handleGdbTraceStart                         ();
        void                                handleGdbTraceStop                          ();
        void                                handleGdbTraceStatus                        ();
        void                                handleGdbTraceFind                          (int frameno);
        void                                handleGdbTraceScan                          (QList<int> frames, int selectedFrame);
        void                                handleGdbTraceScanReply                     (const QString& text);
        void                                handleGdbTraceCollected                     ();
        void                                handleGdbTraceSave                          (QString filename);
        void                                handleGdbThreadListFrames                   ();
        void                                handleGdbThreadListIds                      ();
        void                                handleGdbThreadListGroups                   ();
        void                                handleGdbThreadSelectId                     (int threadid);
        void                                handleGdbThreadSelectFrame                  (int threadid, int frameno);
        void                                handleGdbAdaListTasks                       ();
        void                                handleGdbAdaListExceptions                  ();
        void                                handleGdbSkipList                           ();
        void                                handleGdbSkipAdd                            (QString skipmode, QString skipparameters);
        void                                handleGdbSkipDelete                         (QString skipids);
        void                                handleGdbSkipEnable                         (QString skipids);
        void                                handleGdbSkipDisable                        (QString skipids);
        void                                handleGdbCheckpointList                     ();
        void                                handleGdbCheckpointInsert                   ();
        void                                handleGdbCheckpointSelect                   (QString id);
        void                                handleGdbCheckpointDelete                   (QString ids);
        void                                handleGdbRegisterListNames                  ();
        void                                handleGdbRegisterListValues                 (QString fmt);
        void                                handleGdbRegisterSetValue                   (QString fmt, QString name, QString value);
        void                                handleGdbSignalListNames                    ();
        void                                handleGdbSignalListValues                   (QString names);
        void                                handleGdbSignalSetValue                     (QString name, QString stop, QString print, QString pass);
        void                                handleGdbDataEvaluateExpression             (int expressionid, QString expression);
        void                                handleGdbDataEvaluateExpressionFormat       (int expressionid, QString expression, QString format);
        void                                handleGdbVarObjCreate                       (int expressionid, QString expression);
        void                                handleGdbVarObjListChildren                 (int expressionid, QString objname);
        void                                handleGdbVarObjUpdate                       (int expressionid, QString objname);
        void                                handleGdbVarObjAssign                       (int expressionid, QString objname, QString value);
        void                                handleGdbVarObjDelete                       (int expressionid, QString objname);
        void                                handleGdbVarObjAttributes                   (int objid,        QString objname);
        void                                handleGdbDataListValues                     ();
        void                                handleGdbDataListExpressions                ();
        void                                handleGdbDataAddExpression                  (QString expression);
        void                                handleGdbDataDeleteExpressions              (QString expressionids);
        void                                handleGdbMemoryAddExpression                (QString expression);
        void                                handleGdbArrayAddExpression                 (QString expression);
        void                                handleGdbArray3DAddExpression               (QString expression);
        void                                handleGdbMatrixAddExpression                (QString expression);
        void                                handleGdbStructAddExpression                (QString expression);
        void                                handleGdbVarAddExpression                   (QString expression);
        void                                handleGdbImageAddExpression                 (QString expression);
        void                                handleGdbDataDisplayAddExpression           (QString expression);
        void                                handleGdbMemoryEvaluateExpression           (int expressionid, QString address, int count);
        void                                handleGdbMemoryEvaluateExpression           (int expressionid, QString address, int offset, int count);
        void                                handleGdbAsmEvaluateExpression              (int expressionid, QString address, int count, int mode);
        void                                handleGdbArrayEvaluateExpression            (int expressionid, QString address, int count);
        void                                handleGdbGetAssembly                        (QString address);
        void                                handleGdbGetSourceAndAssembly               (QString address);
        void                                handleGdbParallelStackFrames                (int expressionid);
        void                                handleGdbMemoryVisualizer                   ();
        void                                handleGdbArrayVisualizer                    ();
        void                                handleGdbArray3DVisualizer                  ();
        void                                handleGdbMatrixVisualizer                   ();
        void                                handleGdbStructVisualizer                   ();
        void                                handleGdbVarVisualizer                      ();
        void                                handleGdbImageVisualizer                    ();
        void                                handleGdbParallelStacksVisualizer           ();
        void                                handleGdbDataDisplayVisualizer              ();
        void                                handleGdbMonitor                            ();
        void                                handleSplitterMoved                         (int pos, int index);
        void                                handleGdbAssemblyDisassemblyFlavor          ();
        void                                handleGdbAssemblySymbolDemangling           ();
        void                                handleGdbSchedulerLockingMode               (QString mode);
        void                                handleGdbScheduleMultipleMode               (QString mode);
        void                                handleGdbForkFollowMode                     (QString mode);
        void                                handleGdbLoadMICommands                     ();
        void                                handleGdbSourceScripts                      ();
        void                                handleGdbLoadSkips                          ();
        void                                handleGdbSetArchitectureType                ();

        void                                handleGdbProcessFinished                    (int exitCode, QProcess::ExitStatus exitStatus);
        void                                handleGdbProcessErrored                     (QProcess::ProcessError errorStatus);

        void                                handleAboutToQuit                           ();
        void                                handleDebugOnInit                           ();
        void                                firePendingDebugOnInitCommand               ();

    signals:
        void                                traceFrameScanned                           (int frameno, QString tracepoint);
        void                                traceScanFinished                           ();
        void                                stoppingPointReached                        ();
        void                                sessionTerminated                           ();
        void                                changeWindowTitle                           (QString title);
        void                                assemblyConfigChanged                       ();
        void                                recordSettingsChanged                       ();
        void                                stateChanged                                ();
        void                                gdbCommandLogout                            (const QString& text);

    protected:

    private:
        bool                                isQuitting                                  () const;
        void                                setIsQuitting                               (bool f);

        bool                                startGdb                                    ();
        bool                                startGdbRR                                  ();
        void                                killGdb                                     ();
        void                                sendGdbInterrupt                            (int signal);
        void                                delay                                       (int seconds);

        bool                                _isQuitting;
        QString                             _gdbLauncher;
        QString                             _gdbProgram;
        QString                             _gdbArguments;
        QString                             _gdbProgramOverride;
        QString                             _gdbArgumentsOverride;
        QString                             _gdbRRProgram;
        QString                             _gdbRRArguments;
        QString                             _gdbRRGdbArguments;
        bool                                _gdbASyncMode;
        bool                                _gdbNonStopMode;
        bool                                _gdbServerDebug;
        bool                                _targetRunning;
        bool                                _stackRequested;
        bool                                _traceFrameSelected;
        int                                 _traceFindIgnore;
        int                                 _traceScanID;               // Zero if not scanning.
        int                                 _traceScanEndID;
        QList<int>                          _traceScanFrames;
        int                                 _traceScanSelected;
        QMap<int,QStringList>               _pendingTracepointActions;
        QMap<int,int>                       _pendingTracepointPasscounts;
        QStringList                         _uncheckedTracepoints;      // Created, but not known yet if the target supports tracing.
        bool                                _gdbHandleTerminatingException;
        bool                                _gdbRandomizeStartAddress;
        bool                                _gdbEnablePrettyPrinting;
        QString                             _gdbRecordMode;
        QString                             _gdbRecordDirection;
        QString                             _gdbRemoteTargetType;
        QString                             _gdbArchitectureType;
        QString                             _assemblyDisassemblyFlavor;
        QString                             _assemblySymbolDemangling;
        QString                             _assemblyRegisterFormat;
        QString                             _assemblyDisassemblyMode;
        int                                 _assemblyDisassemblyBytes;

        QString                             _executableName;
        QString                             _executableSymbolName;
        QString                             _executableArguments;
        QString                             _executableWorkingDirectory;
        QString                             _executableBreakpointsFilename;
        QString                             _executableBreakpointFunctionName;
        QString                             _executableBreakpointSourceName;
        bool                                _executableBreakpointFirstInstruction;
        int                                 _executablePid;
        QString                             _executableConnectHostPort;
        QString                             _executableRRTraceDirectory;
        QString                             _executableCoreFilename;
        QString                             _executableLaunchMode;
        QString                             _executableBreakMode;
        QString                             _executableLaunchModeBackup;
        QString                             _executableBreakModeBackup;
        QStringList                         _executablePreGdbCommands;
        QStringList                         _executablePostGdbCommands;
        bool                                _newExecutableFlag;

        GdbMonitor*                         _gdbMonitor;
        QProcess*                           _gdbProcess;

        QVector<int>                        _dataExpressionId;
        QVector<QString>                    _dataExpressionName;

        QStringList                         _ignoreFilePatterns;

        QPointer<SeerDataDisplayVisualizerWidget> _dataDisplayVisualizer; // The one DataDisplay window, like DDD's Data Window.

        // OpenOCD variables
        SeerOpenOCDWidget*                  _openocdWidget;
        QString                             _openocdRunningState;
        // OpenOCD
        QString                             _openocdExe;
        QString                             _openocdOptions;
        // GDB Multiarch
        QString                             _openocdGdbExe;
        QString                             _openocdGdbPort;
        QString                             _openocdTelnetPort;
        QString                             _openocdGdbCommand;
        // Symbol Files
        bool                                _loadAddressEnabled;
        QString                             _loadAddress;
        QString                             _symbolFile;
        QString                             _sourcePath;

        // Openocd Debug On Init
        QString                             _moduleName;
        QString                             _commandToTerm;
        QString                             _kernelModuleSymbolPath;
        QString                             _kernelModuleSourceCodePath;
        QString                             _serialPortPath;

        bool                                _debugOnInitFlag;               // A debug-on-init sequence is in progress.
        QString                             _debugOnInitPendingCommand;     // The '-debug-on-init ...' MI command, held until the target is stopped (fired from handleText() on the *stopped).
};

