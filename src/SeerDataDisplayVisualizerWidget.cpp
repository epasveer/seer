// SPDX-FileCopyrightText: 2026 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#include "SeerDataDisplayVisualizerWidget.h"
#include "SeerHelpPageDialog.h"
#include "SeerUtl.h"
#if QT_VERSION >= QT_VERSION_CHECK(6, 6, 3)
#include <QtGui/QGuiApplication>
#include <QtGui/QStyleHints>
#endif
#include <QtCore/QRegularExpression>
#include <QtCore/QSettings>
#include <QtCore/QSet>
#include <QtCore/QDebug>

// The function in a "$pc" value. "0x401136 <section_scope(int)+8>" -> "section_scope".
static QString functionFromPc (const QString& pc) {

    static const QRegularExpression functionRe("<([^<>+]+(?:<.*>)?[^<>+]*)(?:\\+[0-9]+)?>\\s*$");

    QString function = functionRe.match(pc).captured(1);

    // Drop the parameter list.
    int paren = function.indexOf('(');
    if (paren > 0) {
        function = function.left(paren);
    }

    return function;
}

// The variable names an expression uses. Not member names ("p->next", "s.x"),
// namespace parts ("ns::v"), gdb variables ("$pc"), or text in quotes.
static QSet<QString> expressionNames (const QString& expression) {

    static const QRegularExpression literalRe("\"(?:[^\"\\\\]|\\\\.)*\"|'(?:[^'\\\\]|\\\\.)*'");
    static const QRegularExpression nameRe("(?<![\\w$])(?<!\\.)(?<!->)(?<!::)([A-Za-z_]\\w*)(?!\\w)(?!\\s*::)");

    QString text = expression;
    text.remove(literalRe);

    QSet<QString> names;

    QRegularExpressionMatchIterator i = nameRe.globalMatch(text);

    while (i.hasNext()) {
        names.insert(i.next().captured(1));
    }

    return names;
}

// A Locals or Args display's value, from a "-stack-list-variables --all-values" reply.
// It's made to look like a struct, so the variables are its members.
static QString frameVariablesValue (const QString& text, SeerDataDisplayItem::Kind kind) {

    static const QRegularExpression variableRe("\\{name=\"((?:[^\"\\\\]|\\\\.)*)\"(,arg=\"1\")?(?:,value=\"((?:[^\"\\\\]|\\\\.)*)\")?\\}");

    QStringList members;

    QRegularExpressionMatchIterator i = variableRe.globalMatch(text);

    while (i.hasNext()) {

        QRegularExpressionMatch match = i.next();

        bool isArgument = match.captured(2) != "";

        if (isArgument != (kind == SeerDataDisplayItem::ArgumentsDisplay)) {
            continue;
        }

        members.append(match.captured(1) + " = " + Seer::filterEscapes(match.captured(3)));
    }

    // gdb's "info locals" and "info args" wording.
    if (members.isEmpty()) {
        return (kind == SeerDataDisplayItem::ArgumentsDisplay) ? "No arguments." : "No locals.";
    }

    return "{" + members.join(", ") + "}";
}

SeerDataDisplayVisualizerWidget::SeerDataDisplayVisualizerWidget (QWidget* parent) : QWidget(parent) {

    // Set up UI.
    setupUi(this);

    // Setup the widgets
    setWindowTitle("Seer DataDisplay Visualizer");
    setAttribute(Qt::WA_DeleteOnClose);

    autoRefreshCheckBox->setChecked(true);

    // Connect things.
    QObject::connect(expressionLineEdit,            &QHistoryLineEdit::lineExecuted,                        this,           &SeerDataDisplayVisualizerWidget::handleExpressionLineEdit);
    QObject::connect(undisplayToolButton,           &QToolButton::clicked,                                  this,           &SeerDataDisplayVisualizerWidget::handleUndisplayButton);
    QObject::connect(undisplayAllToolButton,        &QToolButton::clicked,                                  this,           &SeerDataDisplayVisualizerWidget::handleUndisplayAllButton);
    QObject::connect(refreshToolButton,             &QToolButton::clicked,                                  this,           &SeerDataDisplayVisualizerWidget::handleRefreshButton);
    QObject::connect(layoutToolButton,              &QToolButton::clicked,                                  this,           &SeerDataDisplayVisualizerWidget::handleLayoutButton);
    QObject::connect(displaysToolButton,            &QToolButton::clicked,                                  this,           &SeerDataDisplayVisualizerWidget::handleDisplaysButton);
    QObject::connect(printToolButton,               &QToolButton::clicked,                                  graphicsView,   &SeerDataDisplayGraphicsView::printGraph);
    QObject::connect(helpToolButton,                &QToolButton::clicked,                                  this,           &SeerDataDisplayVisualizerWidget::handleHelpButton);
    QObject::connect(graphicsView,                  &SeerDataDisplayGraphicsView::dereferenceRequested,     this,           &SeerDataDisplayVisualizerWidget::handleDereference);
    QObject::connect(graphicsView,                  &SeerDataDisplayGraphicsView::displayRequested,         this,           &SeerDataDisplayVisualizerWidget::handleDisplayRequested);
    QObject::connect(graphicsView,                  &SeerDataDisplayGraphicsView::refreshRequested,         this,           &SeerDataDisplayVisualizerWidget::handleRefreshButton);
    QObject::connect(graphicsView,                  &SeerDataDisplayGraphicsView::displaysEnabled,          this,           &SeerDataDisplayVisualizerWidget::handleDisplaysEnabled);
    QObject::connect(graphicsView,                  &SeerDataDisplayGraphicsView::editDisplaysRequested,    this,           &SeerDataDisplayVisualizerWidget::handleDisplaysButton);
    QObject::connect(graphicsView,                  &SeerDataDisplayGraphicsView::frameDisplayToggled,      this,           &SeerDataDisplayVisualizerWidget::handleFrameDisplayToggled);
#if QT_VERSION >= QT_VERSION_CHECK(6, 6, 3)
    QObject::connect(QGuiApplication::styleHints(), &QStyleHints::colorSchemeChanged,                       this,           &SeerDataDisplayVisualizerWidget::handleThemeChanged);
#endif

    // Colorize icons for theme.
    Seer::colorizeAllIcons(this, Seer::iconColorTheme());

    // Restore window settings.
    readSettings();
}

SeerDataDisplayVisualizerWidget::~SeerDataDisplayVisualizerWidget () {
}

void SeerDataDisplayVisualizerWidget::setVariableName (const QString& name) {

    // Goes through the history like a typed expression. Blank names are ignored.
    expressionLineEdit->setText(name.trimmed());
    expressionLineEdit->execute();
}

QString SeerDataDisplayVisualizerWidget::variableName () const {
    return expressionLineEdit->text();
}

void SeerDataDisplayVisualizerWidget::addDisplay (const QString& expression, SeerDataDisplayItem* from, const QString& fromPath, const QString& address) {

    QString expr = expression.trimmed();

    if (expr == "") {
        return;
    }

    // Already displayed (in this function, if it uses locals)? Point at it instead of making a copy.
    SeerDataDisplayItem* existing = graphicsView->findDisplayByExpression(expr, _currentFunction);

    if (existing) {

        // Asked for again while out of scope. Show it, with gdb's error.
        if (existing->isOutOfScope()) {
            existing->setOutOfScope(false);
        }

        // Asked for again while disabled. Enable it.
        if (existing->isDisplayDisabled()) {
            existing->setDisplayDisabled(false);
            evaluate(existing, false, nullptr, QString());
        }

        aliasFound(from, fromPath, existing, QString());
        return;
    }

    // Shared structures. Something else may already display the data at this address.
    // Get the pointed-to type first, so a struct and its first member aren't confused.
    if (from != nullptr && address != "" && graphicsView->findDisplayByAddress(address) != nullptr) {

        Request request;
        request.kind       = Dereference;
        request.from       = from;
        request.fromPath   = fromPath;
        request.expression = expr;
        request.address    = address;

        int id = Seer::createID();

        _requests.insert(id, request);

        emit varObjCreate(id, expr);

        return;
    }

    SeerDataDisplayItem* display = graphicsView->createDisplay(expr, from, fromPath);

    // A dereferenced pointer's address is known right away.
    if (address != "") {
        display->setAddress(address);
    }

    evaluate(display, true, from, fromPath);
}

void SeerDataDisplayVisualizerWidget::aliasFound (SeerDataDisplayItem* from, const QString& fromPath, SeerDataDisplayItem* existing, const QString& type) {

    if (from) {
        graphicsView->addEdge(from, fromPath, existing, type);
    }

    graphicsView->scene()->clearSelection();
    existing->setSelected(true);
    graphicsView->ensureVisible(existing, 20, 20);
}

void SeerDataDisplayVisualizerWidget::evaluate (SeerDataDisplayItem* display, bool place, SeerDataDisplayItem* from, const QString& fromPath) {

    // Locals and Args are listed, not evaluated. They have no address, type, or scope.
    if (display->isFrameDisplay()) {

        Request request;
        request.kind     = Value;
        request.display  = display;
        request.place    = place;
        request.from     = from;
        request.fromPath = fromPath;

        int id = Seer::createID();

        _requests.insert(id, request);

        emit listStackVariables(id);

        return;
    }

    Request valueRequest;
    valueRequest.kind     = Value;
    valueRequest.display  = display;
    valueRequest.place    = place;
    valueRequest.from     = from;
    valueRequest.fromPath = fromPath;

    Request addressRequest;
    addressRequest.kind    = Address;
    addressRequest.display = display;

    int valueId   = Seer::createID();
    int addressId = Seer::createID();

    _requests.insert(valueId,   valueRequest);
    _requests.insert(addressId, addressRequest);

    emit evaluateVariableExpression(valueId,   display->expression());
    emit evaluateVariableExpression(addressId, "&(" + display->expression() + ")");

    // A new display's scope. If the expression uses the frame's locals, it's the function
    // it's created in, and the display only shows there. Otherwise it's global.
    if (place) {

        Request scopeRequest;
        scopeRequest.kind    = Scope;
        scopeRequest.display = display;

        Request localsRequest;
        localsRequest.kind    = Locals;
        localsRequest.display = display;

        int scopeId  = Seer::createID();
        int localsId = Seer::createID();

        _requests.insert(scopeId,  scopeRequest);
        _requests.insert(localsId, localsRequest);

        emit evaluateVariableExpression(scopeId, "$pc");
        emit listStackVariableNames(localsId);
    }

    // The type doesn't change, so it's only needed once. Retried while unknown (e.g. out of scope).
    if (display->dataType() == "") {

        Request typeRequest;
        typeRequest.kind    = Type;
        typeRequest.display = display;

        int typeId = Seer::createID();

        _requests.insert(typeId, typeRequest);

        emit varObjCreate(typeId, display->expression());
    }
}

bool SeerDataDisplayVisualizerWidget::inOtherScope (const SeerDataDisplayItem* display) const {

    return display->scope() != "" && _currentFunction != "" && display->scope() != _currentFunction;
}

void SeerDataDisplayVisualizerWidget::requestDone () {

    // Every value and address is in. Make the arrows match the pointers.
    if (_requests.isEmpty()) {
        graphicsView->updateEdges();
        graphicsView->notifyDisplaysChanged();
    }
}

void SeerDataDisplayVisualizerWidget::handleText (const QString& text) {

    static const QRegularExpression doneRe("^([0-9]+)\\^done,");
    static const QRegularExpression errorRe("^([0-9]+)\\^error,msg=");

    QRegularExpressionMatch match = doneRe.match(text);
    bool                    done  = match.hasMatch();

    if (done == false) {
        match = errorRe.match(text);
    }

    if (match.hasMatch()) {

        int id = match.captured(1).toInt();

        if (_requests.contains(id) == false) {
            return;
        }

        Request request = _requests.take(id);

        // A varobj was made just to learn a type. Delete it.
        QString type;

        if ((request.kind == Type || request.kind == Dereference) && done) {
            type = Seer::filterEscapes(Seer::parseFirst(text, "type=", '"', '"', false));
            emit varObjDelete(Seer::createID(), Seer::parseFirst(text, "name=", '"', '"', false));
        }

        if (request.kind == CurrentScope) {
            _currentFunction = done ? functionFromPc(Seer::filterEscapes(Seer::parseFirst(text, "value=", '"', '"', false))) : QString();
            requestDone();
            return;
        }

        if (request.kind == Dereference) {

            // Pick the existing display now that the type is known. Otherwise make a new one.
            if (request.from.isNull() == false) {

                SeerDataDisplayItem* existing = graphicsView->findDisplayByExpression(request.expression, _currentFunction);

                if (existing == nullptr) {
                    existing = graphicsView->findDisplayByAddress(request.address, type);
                }

                if (existing) {
                    aliasFound(request.from, request.fromPath, existing, type);

                }else{
                    SeerDataDisplayItem* display = graphicsView->createDisplay(request.expression, request.from, request.fromPath);

                    display->setAddress(request.address);
                    display->setDataType(type);

                    evaluate(display, true, request.from, request.fromPath);
                }
            }

            requestDone();
            return;
        }

        if (request.display.isNull()) {
            requestDone();
            return;
        }

        if (request.kind == Scope) {
            // Provisional. The Locals reply that follows decides if it stays.
            request.display->setScope(done ? functionFromPc(Seer::filterEscapes(Seer::parseFirst(text, "value=", '"', '"', false))) : QString());

            if (request.display->scope() != "") {
                _currentFunction = request.display->scope();
            }

        }else if (request.kind == Locals) {
            static const QRegularExpression nameRe("name=\"([^\"]+)\"");

            QSet<QString> locals;

            if (done) {
                QRegularExpressionMatchIterator i = nameRe.globalMatch(text);
                while (i.hasNext()) {
                    locals.insert(i.next().captured(1));
                }
            }

            if (expressionNames(request.display->expression()).intersects(locals) == false) {
                request.display->setScope("");
            }

        }else if (request.display->isFrameDisplay()) {
            // The selected frame's locals or arguments. They're never out of scope.
            if (done) {
                request.display->setValue(frameVariablesValue(text, request.display->kind()));
            }else{
                request.display->setError(Seer::filterEscapes(Seer::parseFirst(text, "msg=", '"', '"', false)));
            }

            if (request.place) {
                graphicsView->placeDisplay(request.display, request.from, request.fromPath);
            }

        }else if (inOtherScope(request.display)) {
            // Created in another function. Its name means something else here, so it's
            // out of scope until we're back in that function.
            if (request.kind == Value) {
                request.display->setOutOfScope(true);
            }

        }else if (request.kind == Type) {
            request.display->setDataType(type);

        }else if (request.kind == Address) {
            request.display->setAddress(done ? Seer::filterEscapes(Seer::parseFirst(text, "value=", '"', '"', false)) : QString());

        }else{
            if (done) {
                request.display->setValue(Seer::filterEscapes(Seer::parseFirst(text, "value=", '"', '"', false)));

                // Back in scope. Show it again.
                if (request.display->isOutOfScope()) {
                    request.display->setOutOfScope(false);
                }

            }else{
                static const QRegularExpression outOfScopeRe("^No symbol \".*\" in current context\\.$");

                QString msg = Seer::filterEscapes(Seer::parseFirst(text, "msg=", '"', '"', false));

                // Like DDD, a display whose variable has gone out of scope is hidden until
                // it's back in scope. A new display that was never valid stays, showing the error.
                bool wasValid = request.display->hasResult() && request.display->hasError() == false;

                request.display->setError(msg);

                if (request.place == false && (wasValid || request.display->isOutOfScope()) && msg.contains(outOfScopeRe)) {
                    request.display->setOutOfScope(true);
                }
            }

            if (request.place) {
                graphicsView->placeDisplay(request.display, request.from, request.fromPath);
            }
        }

        requestDone();

    // At a stopping point, refresh. Skip the "exited" reasons: the program is gone, and
    // the displays are cleared when the session ends (handleSessionTerminated).
    }else if (text.startsWith("*stopped,reason=\"") && text.startsWith("*stopped,reason=\"exited") == false) {

        // The function we're stopped in, for displays that use locals.
        _currentFunction = text.contains("frame={") ? Seer::parseFirst(text, "func=", '"', '"', false) : QString();

        if (autoRefreshCheckBox->isChecked()) {
            handleRefreshButton();
        }

    }else{
        // Ignore anything else.
    }
}

void SeerDataDisplayVisualizerWidget::handleSessionTerminated () {

    // Like the rest of Seer, clear everything when the program exits.
    _requests.clear();
    _currentFunction.clear();

    graphicsView->removeAllDisplays();
}

void SeerDataDisplayVisualizerWidget::handleExpressionLineEdit (QString expression) {

    addDisplay(expression, nullptr, QString(), QString());

    // QHistoryLineEdit leaves the text for the caller to clear.
    expressionLineEdit->clear();
}

void SeerDataDisplayVisualizerWidget::handleUndisplayButton () {

    graphicsView->removeSelectedDisplays();
}

void SeerDataDisplayVisualizerWidget::handleUndisplayAllButton () {

    graphicsView->removeAllDisplays();
}

void SeerDataDisplayVisualizerWidget::handleRefreshButton () {

    // First, the function we're stopped in. Its reply comes back before the displays' replies.
    Request scopeRequest;
    scopeRequest.kind = CurrentScope;

    int scopeId = Seer::createID();

    _requests.insert(scopeId, scopeRequest);

    emit evaluateVariableExpression(scopeId, "$pc");

    // Disabled displays aren't refreshed.
    for (auto* display : graphicsView->displays()) {
        if (display->isDisplayDisabled() == false) {
            evaluate(display, false, nullptr, QString());
        }
    }
}

void SeerDataDisplayVisualizerWidget::handleDisplaysEnabled (QList<SeerDataDisplayItem*> displays) {

    for (auto* display : displays) {
        evaluate(display, false, nullptr, QString());
    }
}

void SeerDataDisplayVisualizerWidget::handleFrameDisplayToggled (SeerDataDisplayItem::Kind kind) {

    // Like DDD's "Display Local Variables" and "Display Arguments", it's a toggle.
    SeerDataDisplayItem* existing = graphicsView->findFrameDisplay(kind);

    if (existing) {
        graphicsView->removeDisplay(existing);
        return;
    }

    SeerDataDisplayItem* display = graphicsView->createDisplay(kind == SeerDataDisplayItem::ArgumentsDisplay ? "Args" : "Locals", nullptr, QString());

    display->setKind(kind);

    evaluate(display, true, nullptr, QString());
}

void SeerDataDisplayVisualizerWidget::handleLayoutButton () {

    graphicsView->layoutGraph();
}

void SeerDataDisplayVisualizerWidget::handleDisplaysButton () {

    // One dialog. Bring it up if it's already open.
    if (_editor.isNull()) {
        _editor = new SeerDataDisplayEditorDialog(graphicsView, this);
        _editor->setWindowFlag(Qt::Window);

        QObject::connect(_editor, &SeerDataDisplayEditorDialog::displayRequested,    this, &SeerDataDisplayVisualizerWidget::handleDisplayRequested);
        QObject::connect(_editor, &SeerDataDisplayEditorDialog::frameDisplayToggled, this, &SeerDataDisplayVisualizerWidget::handleFrameDisplayToggled);
    }

    _editor->show();
    _editor->raise();
    _editor->activateWindow();
}

void SeerDataDisplayVisualizerWidget::handleHelpButton () {

    SeerHelpPageDialog* help = new SeerHelpPageDialog;
    help->loadFile(":/seer/resources/help/DataDisplayVisualizer.md");
    help->show();
    help->raise();
}

void SeerDataDisplayVisualizerWidget::handleDereference (SeerDataDisplayItem* display, QString path, QString address) {

    addDisplay(SeerDataDisplayItem::dereferenceExpression(path), display, path, address);
}

void SeerDataDisplayVisualizerWidget::handleDisplayRequested (QString expression) {

    addDisplay(expression, nullptr, QString(), QString());
}

void SeerDataDisplayVisualizerWidget::handleThemeChanged () {

    // Colorize icons for theme.
    Seer::colorizeAllIcons(this, Seer::iconColorTheme());

    graphicsView->refreshColors();
}

void SeerDataDisplayVisualizerWidget::writeSettings () {

    QSettings settings;

    settings.beginGroup("datadisplayvisualizerwindow");
    settings.setValue("size",        size());
    settings.setValue("autorefresh", autoRefreshCheckBox->isChecked());
    settings.endGroup();
}

void SeerDataDisplayVisualizerWidget::readSettings () {

    QSettings settings;

    settings.beginGroup("datadisplayvisualizerwindow");
    resize(settings.value("size", QSize(900, 600)).toSize());
    autoRefreshCheckBox->setChecked(settings.value("autorefresh", true).toBool());
    settings.endGroup();
}

void SeerDataDisplayVisualizerWidget::resizeEvent (QResizeEvent* event) {

    writeSettings();

    QWidget::resizeEvent(event);
}

