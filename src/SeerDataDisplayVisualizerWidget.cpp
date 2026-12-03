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
#include <QtCore/QDebug>

SeerDataDisplayVisualizerWidget::SeerDataDisplayVisualizerWidget (QWidget* parent) : QWidget(parent) {

    // Set up UI.
    setupUi(this);

    // Setup the widgets
    setWindowTitle("Seer DataDisplay Visualizer");
    setAttribute(Qt::WA_DeleteOnClose);

    autoRefreshCheckBox->setChecked(true);

    // Connect things.
    QObject::connect(expressionLineEdit,            &QHistoryLineEdit::lineExecuted,                this,  &SeerDataDisplayVisualizerWidget::handleExpressionLineEdit);
    QObject::connect(undisplayToolButton,           &QToolButton::clicked,                          this,  &SeerDataDisplayVisualizerWidget::handleUndisplayButton);
    QObject::connect(undisplayAllToolButton,        &QToolButton::clicked,                          this,  &SeerDataDisplayVisualizerWidget::handleUndisplayAllButton);
    QObject::connect(refreshToolButton,             &QToolButton::clicked,                          this,  &SeerDataDisplayVisualizerWidget::handleRefreshButton);
    QObject::connect(layoutToolButton,              &QToolButton::clicked,                          this,  &SeerDataDisplayVisualizerWidget::handleLayoutButton);
    QObject::connect(printToolButton,               &QToolButton::clicked,                          graphicsView,  &SeerDataDisplayGraphicsView::printGraph);
    QObject::connect(helpToolButton,                &QToolButton::clicked,                          this,  &SeerDataDisplayVisualizerWidget::handleHelpButton);
    QObject::connect(graphicsView,                  &SeerDataDisplayGraphicsView::dereferenceRequested,     this,  &SeerDataDisplayVisualizerWidget::handleDereference);
    QObject::connect(graphicsView,                  &SeerDataDisplayGraphicsView::displayRequested,         this,  &SeerDataDisplayVisualizerWidget::handleDisplayRequested);
    QObject::connect(graphicsView,                  &SeerDataDisplayGraphicsView::refreshRequested,         this,  &SeerDataDisplayVisualizerWidget::handleRefreshButton);
#if QT_VERSION >= QT_VERSION_CHECK(6, 6, 3)
    QObject::connect(QGuiApplication::styleHints(), &QStyleHints::colorSchemeChanged,               this,  &SeerDataDisplayVisualizerWidget::handleThemeChanged);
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

    // Already displayed? Point at it instead of making a copy.
    SeerDataDisplayItem* existing = graphicsView->findDisplayByExpression(expr);

    // Shared structures. Something else already displays the data at this address.
    if (existing == nullptr && from != nullptr && address != "") {
        existing = graphicsView->findDisplayByAddress(address);
    }

    if (existing) {

        if (from) {
            graphicsView->addEdge(from, fromPath, existing);
        }

        graphicsView->scene()->clearSelection();
        existing->setSelected(true);
        graphicsView->ensureVisible(existing, 20, 20);

        return;
    }

    SeerDataDisplayItem* display = graphicsView->createDisplay(expr, from, fromPath);

    // A dereferenced pointer's address is known right away.
    if (address != "") {
        display->setAddress(address);
    }

    evaluate(display, true, from, fromPath);
}

void SeerDataDisplayVisualizerWidget::evaluate (SeerDataDisplayItem* display, bool place, SeerDataDisplayItem* from, const QString& fromPath) {

    Request valueRequest;
    valueRequest.display  = display;
    valueRequest.place    = place;
    valueRequest.from     = from;
    valueRequest.fromPath = fromPath;

    Request addressRequest;
    addressRequest.display   = display;
    addressRequest.isAddress = true;

    int valueId   = Seer::createID();
    int addressId = Seer::createID();

    _requests.insert(valueId,   valueRequest);
    _requests.insert(addressId, addressRequest);

    emit evaluateVariableExpression(valueId,   display->expression());
    emit evaluateVariableExpression(addressId, "&(" + display->expression() + ")");
}

void SeerDataDisplayVisualizerWidget::handleText (const QString& text) {

    static const QRegularExpression doneRe("^([0-9]+)\\^done,value=");
    static const QRegularExpression errorRe("^([0-9]+)\\^error,msg=");

    if (text.contains(doneRe)) {

        int id = text.section('^', 0,0).toInt();

        if (_requests.contains(id) == false) {
            return;
        }

        Request request = _requests.take(id);

        if (request.display.isNull()) {
            return;
        }

        QString value = Seer::filterEscapes(Seer::parseFirst(text, "value=", '"', '"', false));

        if (request.isAddress) {
            request.display->setAddress(value);
        }else{
            request.display->setValue(value);

            if (request.place) {
                graphicsView->placeDisplay(request.display, request.from, request.fromPath);
            }
        }

    }else if (text.contains(errorRe)) {

        int id = text.section('^', 0,0).toInt();

        if (_requests.contains(id) == false) {
            return;
        }

        Request request = _requests.take(id);

        if (request.display.isNull()) {
            return;
        }

        QString msg = Seer::filterEscapes(Seer::parseFirst(text, "msg=", '"', '"', false));

        if (request.isAddress) {
            request.display->setAddress("");
        }else{
            request.display->setError(msg);

            if (request.place) {
                graphicsView->placeDisplay(request.display, request.from, request.fromPath);
            }
        }

    // At a stopping point, refresh.
    }else if (text.startsWith("*stopped,reason=\"")) {

        if (autoRefreshCheckBox->isChecked()) {
            handleRefreshButton();
        }

    }else{
        // Ignore anything else.
    }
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

    for (auto* display : graphicsView->displays()) {
        evaluate(display, false, nullptr, QString());
    }
}

void SeerDataDisplayVisualizerWidget::handleLayoutButton () {

    graphicsView->layoutGraph();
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

