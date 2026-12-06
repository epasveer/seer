// SPDX-FileCopyrightText: 2021 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#include "SeerVariableLoggerBrowserWidget.h"
#include "SeerUtl.h"
#include <QtWidgets/QTreeWidget>
#include <QtWidgets/QTreeWidgetItemIterator>
#include <QtWidgets/QApplication>
#include <QtWidgets/QMenu>
#include <QtGui/QFontDatabase>
#include <QtGui/QClipboard>
#include <QtGui/QActionGroup>
#include <QtCore/QSettings>
#include <QtCore/QTime>
#include <QtCore/QDebug>
#include <QAction>

SeerVariableLoggerBrowserWidget::SeerVariableLoggerBrowserWidget (QWidget* parent) : QWidget(parent) {

    // Construct the UI.
    setupUi(this);

    // Setup the widgets
    variablesTreeWidget->setMouseTracking(true);
    variablesTreeWidget->setSortingEnabled(false);
    variablesTreeWidget->setContextMenuPolicy(Qt::CustomContextMenu);
    variablesTreeWidget->setSelectionMode(QAbstractItemView::ExtendedSelection);
    variablesTreeWidget->resizeColumnToContents(0); // timestamp
    variablesTreeWidget->resizeColumnToContents(1); // name
    variablesTreeWidget->resizeColumnToContents(2); // value
    variablesTreeWidget->resizeColumnToContents(3); // id
    variablesTreeWidget->setColumnHidden(3, true);  // Hide the 'id' column.
    variablesTreeWidget->clear();

    // Default format menu. The action's data is the format letter. "" is the natural format.
    _formatMenu = new QMenu(this);

    QActionGroup* formatGroup = new QActionGroup(_formatMenu);
    formatGroup->setExclusive(true);

    const QList<QPair<QString,QString>> formats = {
        { "Natural :n",  ""  },
        { "Hex :x",      "x" },
        { "Octal :o",    "o" },
        { "Decimal :d",  "d" },
        { "Binary :t",   "t" },
        { "Float :f",    "f" },
    };

    for (const QPair<QString,QString>& f : formats) {
        QAction* action = _formatMenu->addAction(f.first);
        action->setData(f.second);
        action->setCheckable(true);
        formatGroup->addAction(action);
    }

    variableFormatPushButton->setMenu(_formatMenu);

    // Connect things.
    QObject::connect(this,                           &SeerVariableLoggerBrowserWidget::evaluateVariableExpression,      this, &SeerVariableLoggerBrowserWidget::handleEvaluateVariableExpression);
    QObject::connect(variableAddLineEdit,            &QLineEdit::returnPressed,                                         this, &SeerVariableLoggerBrowserWidget::handleAddLineEdit);
    QObject::connect(variableDeleteToolButton,       &QToolButton::clicked,                                             this, &SeerVariableLoggerBrowserWidget::handleDeleteToolButton);
    QObject::connect(variableDeleteAllToolButton,    &QToolButton::clicked,                                             this, &SeerVariableLoggerBrowserWidget::handleDeleteAllToolButton);
    QObject::connect(variablesTreeWidget,            &QTreeWidget::itemCollapsed,                                       this, &SeerVariableLoggerBrowserWidget::handleItemCollapsed);
    QObject::connect(variablesTreeWidget,            &QTreeWidget::itemExpanded,                                        this, &SeerVariableLoggerBrowserWidget::handleItemExpanded);
    QObject::connect(variablesTreeWidget,            &QTreeWidget::itemEntered,                                         this, &SeerVariableLoggerBrowserWidget::handleItemEntered);
    QObject::connect(variablesTreeWidget,            &QTreeWidget::customContextMenuRequested,                          this, &SeerVariableLoggerBrowserWidget::handleContextMenu);
    QObject::connect(_formatMenu,                    &QMenu::triggered,                                                 this, &SeerVariableLoggerBrowserWidget::handleFormatMenuTriggered);

    // Read state.
    readSettings();
}

SeerVariableLoggerBrowserWidget::~SeerVariableLoggerBrowserWidget () {
}

void SeerVariableLoggerBrowserWidget::handleText (const QString& text) {

    QApplication::setOverrideCursor(Qt::BusyCursor);

    while (1) {
        if (text.contains(QRegularExpression("^([0-9]+)\\^done,value="))) {

            // "6^done,value=\"\\\"abc\\\"\""

            QString id_text    = text.section('^', 0,0);
            QString value_text = Seer::parseFirst(text, "value=", '"', '"', false);

            if (_ids.contains(id_text.toInt()) == false) {
                break;
            }

            // If with brackets (a structure), filter out excess '\n'
            // in case pretty-print-on is used.
            if (value_text.front() == '{' && value_text.back() == '}') {
                value_text = Seer::filterBareNewLines(value_text);
            }

            QList<QTreeWidgetItem*> matches = variablesTreeWidget->findItems(id_text, Qt::MatchExactly, 3);

            if (matches.size() > 0) {

                QTreeWidgetItem* match = matches[0];

                Q_ASSERT(match->parent() == NULL);

                QString timestamp_text = match->text(0);
                QString name_text      = match->text(1);

                // Populate the tree.
                handleItemCreate(match, id_text, timestamp_text, name_text, value_text);

                emit raiseTab();
            }

        }else if (text.contains(QRegularExpression("^([0-9]+)\\^error,msg="))) {

            // "1^error,msg=\"No symbol \\\"j\\\" in current context.\""

            QString id_text  = text.section('^', 0,0);
            QString msg_text = Seer::parseFirst(text, "msg=", '"', '"', false);

            if (_ids.contains(id_text.toInt()) == true) {

                QList<QTreeWidgetItem*> matches = variablesTreeWidget->findItems(id_text, Qt::MatchExactly, 3);

                if (matches.size() > 0) {
                    matches.first()->setText(1, ""); // Overwrite "name" with "" because it's not a valid "name".
                    matches.first()->setText(2, Seer::filterEscapes(msg_text));
                }

                emit raiseTab();
            }

        }else{
            // Ignore others.
        }

        // Resize columns.
        variablesTreeWidget->resizeColumnToContents(0);
        variablesTreeWidget->resizeColumnToContents(1);
        variablesTreeWidget->resizeColumnToContents(2);
        variablesTreeWidget->resizeColumnToContents(3);

        // Scroll to the bottom.
        QTreeWidgetItem* lastItem = variablesTreeWidget->topLevelItem(variablesTreeWidget->topLevelItemCount()-1);
        if (lastItem) {
            variablesTreeWidget->scrollToItem(lastItem);
        }

        break;
    }

    // Set the cursor back.
    QApplication::restoreOverrideCursor();
}

void SeerVariableLoggerBrowserWidget::handleSessionTerminated () {

    // Delete previous contents.
    variablesTreeWidget->clear();
}

void SeerVariableLoggerBrowserWidget::handleEvaluateVariableExpression (int expressionid, QString expression) {

    QString id_text = QString::number(expressionid);

    if (_ids.contains(id_text.toInt()) == false) {
        return;
    }

    // Add new item. Will be filled in by handleText().
    QTreeWidgetItem* item = new QTreeWidgetItem;
    item->setText(0, QTime::currentTime().toString(Qt::TextDate));
    item->setText(1, expression);
    item->setText(2, "");
    item->setText(3, id_text);

    item->setFont(2, QFontDatabase::systemFont(QFontDatabase::FixedFont));

    variablesTreeWidget->addTopLevelItem(item);

    // Resize columns done later in handleText().
}

void SeerVariableLoggerBrowserWidget::addVariableExpression (QString expression) {

    // Split off an optional format suffix, like "st:x". If none, use the default format.
    // A ":n" suffix asks for the natural format, overriding the default.
    QString format;
    expression = Seer::splitFormatSuffix(expression, format);

    if (format == "") {
        format = _defaultFormat;
    }

    if (expression != "") {

        int id = Seer::createID();

        _ids.insert(id); // Keep track of which ones are entered.

        emit evaluateVariableExpression(id, expression, format);
    }
}

void SeerVariableLoggerBrowserWidget::handleAddLineEdit () {

    QString expression = variableAddLineEdit->text();

    variableAddLineEdit->clear();

    // Split off an optional format suffix, like "st:x". If none, use the default format.
    // A ":n" suffix asks for the natural format, overriding the default.
    QString format;
    expression = Seer::splitFormatSuffix(expression, format);

    if (format == "") {
        format = _defaultFormat;
    }

    if (expression != "") {

        int id = Seer::createID();

        _ids.insert(id); // Keep track of which ones are entered.

        emit evaluateVariableExpression(id, expression, format);
    }
}

void SeerVariableLoggerBrowserWidget::handleDeleteToolButton () {

    // Get selected tree items.
    QList<QTreeWidgetItem*> items = variablesTreeWidget->selectedItems();

    // Remove them.
    for (int i=0; i<items.size(); i++) {
        delete items[i];
    }

    // Resize columns.
    variablesTreeWidget->resizeColumnToContents(0);
    variablesTreeWidget->resizeColumnToContents(1);
    variablesTreeWidget->resizeColumnToContents(2);
    variablesTreeWidget->resizeColumnToContents(3);
}

void SeerVariableLoggerBrowserWidget::handleDeleteAllToolButton () {

    // Remove all.
    variablesTreeWidget->clear();

    // Resize columns.
    variablesTreeWidget->resizeColumnToContents(0);
    variablesTreeWidget->resizeColumnToContents(1);
    variablesTreeWidget->resizeColumnToContents(2);
    variablesTreeWidget->resizeColumnToContents(3);
}

void SeerVariableLoggerBrowserWidget::handleItemExpanded (QTreeWidgetItem* item) {

    Q_UNUSED(item);

    variablesTreeWidget->resizeColumnToContents(0);
    variablesTreeWidget->resizeColumnToContents(1);
    variablesTreeWidget->resizeColumnToContents(2);
    variablesTreeWidget->resizeColumnToContents(3);
}

void SeerVariableLoggerBrowserWidget::handleItemCollapsed (QTreeWidgetItem* item) {

    Q_UNUSED(item);

    variablesTreeWidget->resizeColumnToContents(0);
    variablesTreeWidget->resizeColumnToContents(1);
    variablesTreeWidget->resizeColumnToContents(2);
    variablesTreeWidget->resizeColumnToContents(3);
}

void SeerVariableLoggerBrowserWidget::handleItemEntered (QTreeWidgetItem* item, int column) {

    Q_UNUSED(column);

    item->setToolTip(0, item->text(0) + " : " + item->text(1) + " : " + Seer::elideText(item->text(2), Qt::ElideRight, 100));

    for (int i=1; i<variablesTreeWidget->columnCount(); i++) { // Copy tooltip to other columns.
        item->setToolTip(i, item->toolTip(0));
    }
}

void SeerVariableLoggerBrowserWidget::handleItemCreate (QTreeWidgetItem* parentItem, const QString& id_text, const QString& timestamp_text, const QString& name_text, const QString& value_text) {

    // Add the complex entry to the tree.
    if (Seer::hasBookends(value_text, '{', '}')) {

        // Remove bookends
        QString text = Seer::filterBookends(value_text, '{', '}');

        // Set the flatvalue text.
        parentItem->setText(0, timestamp_text);
        parentItem->setText(1, name_text);
        parentItem->setText(2, Seer::filterEscapes(text));
        parentItem->setFont(2, QFontDatabase::systemFont(QFontDatabase::FixedFont));
        parentItem->setText(3, id_text);

        // Convert to a list of name/value pairs.
        QStringList nv_pairs;
        if (text.startsWith("{"))
        {
            // String might describe an array: {a=1, b=1},{a=1, b=1},{a=1, b=1},{a=1, b=1}
            // parentItem->text(0) is timestamp -> parent name should be parentItem->text(1)
            nv_pairs = Seer::parseArray(parentItem->text(1), text);         
        }
        else
        {
            nv_pairs = Seer::parseCommaList(text, '{', '}');
        }

        // Go through each pair and add the name and its value to the tree.
        for (const auto& nv : nv_pairs) {

            QStringPair pair = Seer::parseNameValue(nv, '=');

            // Create a new item and attach it to the parent.
            QTreeWidgetItem* item = new QTreeWidgetItem;

            handleItemCreate(item, id_text, timestamp_text, pair.first, pair.second);

            parentItem->addChild(item);
        }

    // Add the simple entry to the tree.
    }else{
        parentItem->setText(0, timestamp_text);
        parentItem->setText(1, name_text);
        parentItem->setText(2, Seer::filterEscapes(value_text));
        parentItem->setFont(2, QFontDatabase::systemFont(QFontDatabase::FixedFont));
        parentItem->setText(3, id_text);
    }
}

void SeerVariableLoggerBrowserWidget::handleContextMenu (const QPoint& pos) {

    // Get the item at the cursor.
    QTreeWidgetItem* item = variablesTreeWidget->itemAt(pos);

    // Construct the menu.
    QAction* addMemoryVisualizerAction               = new QAction();
    QAction* addMemoryAsteriskVisualizerAction       = new QAction();
    QAction* addMemoryAmpersandVisualizerAction      = new QAction();
    QAction* addArrayVisualizerAction                = new QAction();
    QAction* addArrayAsteriskVisualizerAction        = new QAction();
    QAction* addArrayAmpersandVisualizerAction       = new QAction();
    QAction* addMatrixVisualizerAction               = new QAction();
    QAction* addMatrixAsteriskVisualizerAction       = new QAction();
    QAction* addMatrixAmpersandVisualizerAction      = new QAction();
    QAction* addStructVisualizerAction               = new QAction();
    QAction* addStructAsteriskVisualizerAction       = new QAction();
    QAction* addStructAmpersandVisualizerAction      = new QAction();
    QAction* addDataDisplayVisualizerAction          = new QAction();
    QAction* addDataDisplayAsteriskVisualizerAction  = new QAction();
    QAction* addDataDisplayAmpersandVisualizerAction = new QAction();

    QMenu menu("Options", this);

    QMenu memoryVisualizerMenu("Add variable to a Memory Visualizer");
    memoryVisualizerMenu.addAction(addMemoryVisualizerAction);
    memoryVisualizerMenu.addAction(addMemoryAsteriskVisualizerAction);
    memoryVisualizerMenu.addAction(addMemoryAmpersandVisualizerAction);
    menu.addMenu(&memoryVisualizerMenu);

    QMenu arrayVisualizerMenu("Add variable to an Array 2D Visualizer");
    arrayVisualizerMenu.addAction(addArrayVisualizerAction);
    arrayVisualizerMenu.addAction(addArrayAsteriskVisualizerAction);
    arrayVisualizerMenu.addAction(addArrayAmpersandVisualizerAction);
    menu.addMenu(&arrayVisualizerMenu);

    QMenu matrixVisualizerMenu("Add variable to a Matrix Visualizer");
    matrixVisualizerMenu.addAction(addMatrixVisualizerAction);
    matrixVisualizerMenu.addAction(addMatrixAsteriskVisualizerAction);
    matrixVisualizerMenu.addAction(addMatrixAmpersandVisualizerAction);
    menu.addMenu(&matrixVisualizerMenu);

    QMenu structVisualizerMenu("Add variable to a Struct Visualizer");
    structVisualizerMenu.addAction(addStructVisualizerAction);
    structVisualizerMenu.addAction(addStructAsteriskVisualizerAction);
    structVisualizerMenu.addAction(addStructAmpersandVisualizerAction);
    menu.addMenu(&structVisualizerMenu);

    QMenu dataDisplayVisualizerMenu("Add variable to a DataDisplay Visualizer");
    dataDisplayVisualizerMenu.addAction(addDataDisplayVisualizerAction);
    dataDisplayVisualizerMenu.addAction(addDataDisplayAsteriskVisualizerAction);
    dataDisplayVisualizerMenu.addAction(addDataDisplayAmpersandVisualizerAction);
    menu.addMenu(&dataDisplayVisualizerMenu);

    QAction* deleteAction        = menu.addAction("Delete selected");
    QAction* deleteAllAction     = menu.addAction("Delete all");
    QAction* copyAction          = menu.addAction("Copy selected");
    QAction* copyValueOnlyAction = menu.addAction("Copy selected value");
    QAction* copyAllAction       = menu.addAction("Copy all");

    QString actionText;
    if (item != 0) {
        actionText = item->text(1);
    }

    QString variable;
    if (item != 0) {
        // Build up a variable string, incase it is a nested struct.
        QTreeWidgetItem* i = item;
        variable = item->text(1);
        while (i->parent() != 0) {
            variable = i->parent()->text(1) + "." + variable;
            i = i->parent();
        }
    }

    // Remove potential '&' and '*' characters at start of string.
    variable.remove(QRegularExpression("^[\\*\\&]*"));

    addMemoryVisualizerAction->setText(QString("\"%1\"").arg(actionText));
    addMemoryAsteriskVisualizerAction->setText(QString("\"*%1\"").arg(actionText));
    addMemoryAmpersandVisualizerAction->setText(QString("\"&&%1\"").arg(actionText));
    addArrayVisualizerAction->setText(QString("\"%1\"").arg(actionText));
    addArrayAsteriskVisualizerAction->setText(QString("\"*%1\"").arg(actionText));
    addArrayAmpersandVisualizerAction->setText(QString("\"&&%1\"").arg(actionText));
    addMatrixVisualizerAction->setText(QString("\"%1\"").arg(actionText));
    addMatrixAsteriskVisualizerAction->setText(QString("\"*%1\"").arg(actionText));
    addMatrixAmpersandVisualizerAction->setText(QString("\"&&%1\"").arg(actionText));
    addStructVisualizerAction->setText(QString("\"%1\"").arg(actionText));
    addStructAsteriskVisualizerAction->setText(QString("\"*%1\"").arg(actionText));
    addStructAmpersandVisualizerAction->setText(QString("\"&&%1\"").arg(actionText));
    addDataDisplayVisualizerAction->setText(QString("\"%1\"").arg(actionText));
    addDataDisplayAsteriskVisualizerAction->setText(QString("\"*%1\"").arg(actionText));
    addDataDisplayAmpersandVisualizerAction->setText(QString("\"&&%1\"").arg(actionText));


    // If no selected item, disable everything but allow 'copyall' and 'deleteall'.
    if (item == 0) {
        memoryVisualizerMenu.setEnabled(false);
        arrayVisualizerMenu.setEnabled(false);
        matrixVisualizerMenu.setEnabled(false);
        structVisualizerMenu.setEnabled(false);
        dataDisplayVisualizerMenu.setEnabled(false);
        deleteAction->setEnabled(false);
        copyAction->setEnabled(false);
    }

    // Execute the menu. Return if nothing.
    QAction* action = menu.exec(variablesTreeWidget->mapToGlobal(pos));

    if (action == 0) {
        return;
    }

    if (action == deleteAction) {
        handleDeleteToolButton();
    }

    if (action == deleteAllAction) {
        handleDeleteAllToolButton();
    }

    if (action == copyAction || action == copyAllAction || action == copyValueOnlyAction) {
        // Get selected tree items.
        QList<QTreeWidgetItem*> items;

        // Get list of 'select' items.
        if (action == copyAction || action == copyValueOnlyAction) {
            items = variablesTreeWidget->selectedItems();
        }

        // Get list of 'all' items.
        if (action == copyAllAction) {
            items = variablesTreeWidget->findItems(QString("*"), Qt::MatchWrap | Qt::MatchWildcard);
        }

        // Populate the clipboard.
        if (items.size() == 0) {
            return;
        }

        QClipboard* clipboard = QGuiApplication::clipboard();

        QString text;

        for (int i=0; i<items.size(); i++) {

            if (i != 0) {
                text += '\n';
            }

            if (action != copyValueOnlyAction) {
                text += items[i]->text(1) + ":" + items[i]->text(2);
            } else {
                text += items[i]->text(2);
            }
        }

        clipboard->setText(text, QClipboard::Clipboard);
        clipboard->setText(text, QClipboard::Selection);
    }

    // Handle adding memory to visualize.
    if (action == addMemoryVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addMemoryVisualizer(variable);
        }

        return;
    }

    // Handle adding memory to visualize.
    if (action == addMemoryAsteriskVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addMemoryVisualizer(QString("*") + variable);
        }

        return;
    }

    // Handle adding memory to visualize.
    if (action == addMemoryAmpersandVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addMemoryVisualizer(QString("&") + variable);
        }

        return;
    }

    // Handle adding array to visualize.
    if (action == addArrayVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addArrayVisualizer(variable);
        }

        return;
    }

    // Handle adding array to visualize.
    if (action == addArrayAsteriskVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addArrayVisualizer(QString("*") + variable);
        }

        return;
    }

    // Handle adding array to visualize.
    if (action == addArrayAmpersandVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addArrayVisualizer(QString("&") + variable);
        }

        return;
    }

    // Handle adding matrix to visualize.
    if (action == addMatrixVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addMatrixVisualizer(variable);
        }

        return;
    }

    // Handle adding matrix to visualize.
    if (action == addMatrixAsteriskVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addMatrixVisualizer(QString("*") + variable);
        }

        return;
    }

    // Handle adding matrix to visualize.
    if (action == addMatrixAmpersandVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addMatrixVisualizer(QString("&") + variable);
        }

        return;
    }

    // Handle adding struct to visualize.
    if (action == addStructVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addStructVisualizer(variable);
        }

        return;
    }

    // Handle adding struct to visualize.
    if (action == addStructAsteriskVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addStructVisualizer(QString("*") + variable);
        }

        return;
    }

    // Handle adding struct to visualize.
    if (action == addStructAmpersandVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addStructVisualizer(QString("&") + variable);
        }

        return;
    }

    // Handle adding DataDisplay to visualize.
    if (action == addDataDisplayVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addDataDisplayVisualizer(variable);
        }

        return;
    }

    // Handle adding DataDisplay to visualize.
    if (action == addDataDisplayAsteriskVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addDataDisplayVisualizer(QString("*") + variable);
        }

        return;
    }

    // Handle adding DataDisplay to visualize.
    if (action == addDataDisplayAmpersandVisualizerAction) {

        // Emit the signals.
        if (variable != "") {
            emit addDataDisplayVisualizer(QString("&") + variable);
        }

        return;
    }
}

void SeerVariableLoggerBrowserWidget::handleFormatMenuTriggered (QAction* action) {

    if (action == 0) {
        return;
    }

    setDefaultFormat(action->data().toString());

    writeSettings();
}

void SeerVariableLoggerBrowserWidget::setDefaultFormat (const QString& format) {

    // Find the menu entry for this format. Fall back to "Natural :n" for an unknown one.
    QAction* match = 0;

    for (QAction* action : _formatMenu->actions()) {
        if (action->data().toString() == format) {
            match = action;
            break;
        }
    }

    if (match == 0) {
        match = _formatMenu->actions().first();
    }

    match->setChecked(true);

    _defaultFormat = match->data().toString();

    variableFormatPushButton->setText(match->text());
}

void SeerVariableLoggerBrowserWidget::readSettings () {

    QSettings settings;
    QString   format;

    settings.beginGroup("variableloggerwindow"); {
        format = settings.value("defaultformat", format).toString();
    } settings.endGroup();

    setDefaultFormat(format);
}

void SeerVariableLoggerBrowserWidget::writeSettings () {

    QSettings settings;

    settings.beginGroup("variableloggerwindow"); {
        settings.setValue("defaultformat", _defaultFormat);
    } settings.endGroup();
}
