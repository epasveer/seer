// SPDX-FileCopyrightText: 2026 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#include "SeerDataDisplayEditorDialog.h"
#include <QtWidgets/QTreeWidget>
#include <QtWidgets/QHeaderView>
#include <QtWidgets/QPushButton>
#include <QtWidgets/QInputDialog>
#include <QtWidgets/QVBoxLayout>
#include <QtWidgets/QHBoxLayout>
#include <QtCore/QSet>
#include <QtCore/QSettings>

enum Column { NumColumn, ExpressionColumn, StateColumn, ScopeColumn, AddressColumn };

SeerDataDisplayEditorDialog::SeerDataDisplayEditorDialog (SeerDataDisplayGraphicsView* view, QWidget* parent) : QDialog(parent) {

    _view    = view;
    _syncing = false;

    setWindowTitle("Seer DataDisplay Displays");
    setAttribute(Qt::WA_DeleteOnClose);

    _tree = new QTreeWidget(this);
    _tree->setHeaderLabels({"Num", "Expression", "State", "Scope", "Address"});
    _tree->setRootIsDecorated(false);
    _tree->setUniformRowHeights(true);
    _tree->setAllColumnsShowFocus(true);
    _tree->setSelectionMode(QAbstractItemView::ExtendedSelection);
    _tree->setSortingEnabled(false);
    _tree->header()->setStretchLastSection(true);

    _displayButton   = new QPushButton("Display...", this);
    _localsButton    = new QPushButton("Locals",     this);
    _argumentsButton = new QPushButton("Args",       this);
    _enableButton    = new QPushButton("Enable",     this);
    _disableButton   = new QPushButton("Disable",    this);
    _undisplayButton = new QPushButton("Undisplay",  this);

    QPushButton* closeButton = new QPushButton("Close", this);

    _displayButton->setToolTip("Display a new expression.");
    _localsButton->setToolTip("Display the local variables of the selected frame. Press again to remove it.");
    _argumentsButton->setToolTip("Display the arguments of the selected frame. Press again to remove it.");
    _enableButton->setToolTip("Enable the selected displays.");

    // Down while the display is shown, like the checkable menu items.
    _localsButton->setCheckable(true);
    _argumentsButton->setCheckable(true);
    _disableButton->setToolTip("Disable the selected displays.");
    _undisplayButton->setToolTip("Undisplay the selected displays.");

    QHBoxLayout* buttons = new QHBoxLayout;
    buttons->addWidget(_displayButton);
    buttons->addWidget(_localsButton);
    buttons->addWidget(_argumentsButton);
    buttons->addWidget(_enableButton);
    buttons->addWidget(_disableButton);
    buttons->addWidget(_undisplayButton);
    buttons->addStretch();
    buttons->addWidget(closeButton);

    QVBoxLayout* layout = new QVBoxLayout(this);
    layout->addWidget(_tree);
    layout->addLayout(buttons);

    readSettings();

    QObject::connect(_tree,             &QTreeWidget::itemSelectionChanged,             this, &SeerDataDisplayEditorDialog::handleSelectionChanged);
    QObject::connect(_displayButton,    &QPushButton::clicked,                          this, &SeerDataDisplayEditorDialog::handleDisplayButton);
    QObject::connect(_localsButton,     &QPushButton::clicked,                          this, [this] { emit frameDisplayToggled(SeerDataDisplayItem::LocalsDisplay);    refresh(); });
    QObject::connect(_argumentsButton,  &QPushButton::clicked,                          this, [this] { emit frameDisplayToggled(SeerDataDisplayItem::ArgumentsDisplay); refresh(); });
    QObject::connect(_enableButton,     &QPushButton::clicked,                          this, &SeerDataDisplayEditorDialog::handleEnableButton);
    QObject::connect(_disableButton,    &QPushButton::clicked,                          this, &SeerDataDisplayEditorDialog::handleDisableButton);
    QObject::connect(_undisplayButton,  &QPushButton::clicked,                          this, &SeerDataDisplayEditorDialog::handleUndisplayButton);
    QObject::connect(closeButton,       &QPushButton::clicked,                          this, &QDialog::close);
    QObject::connect(view,              &SeerDataDisplayGraphicsView::displaysChanged,  this, &SeerDataDisplayEditorDialog::refresh);
    QObject::connect(view->scene(),     &QGraphicsScene::selectionChanged,              this, &SeerDataDisplayEditorDialog::handleSceneSelectionChanged);

    refresh();
    handleSceneSelectionChanged();
}

SeerDataDisplayEditorDialog::~SeerDataDisplayEditorDialog () {
}

void SeerDataDisplayEditorDialog::writeSettings () {

    QSettings settings;

    settings.beginGroup("datadisplayeditordialog");
    settings.setValue("size", size());
    settings.endGroup();
}

void SeerDataDisplayEditorDialog::readSettings () {

    QSettings settings;

    settings.beginGroup("datadisplayeditordialog");
    resize(settings.value("size", QSize(600, 300)).toSize());
    settings.endGroup();
}

void SeerDataDisplayEditorDialog::resizeEvent (QResizeEvent* event) {

    writeSettings();

    QDialog::resizeEvent(event);
}

void SeerDataDisplayEditorDialog::refresh () {

    if (_view.isNull()) {
        return;
    }

    // Rebuild the list, keeping the selection.
    QSet<int> selected;

    for (auto* item : _tree->selectedItems()) {
        selected.insert(item->data(NumColumn, Qt::UserRole).toInt());
    }

    _localsButton->setChecked(_view->findFrameDisplay(SeerDataDisplayItem::LocalsDisplay) != nullptr);
    _argumentsButton->setChecked(_view->findFrameDisplay(SeerDataDisplayItem::ArgumentsDisplay) != nullptr);

    _syncing = true;

    _tree->clear();

    for (auto* d : _view->displays()) {

        QString state = "enabled";

        if (d->isDisplayDisabled()) {
            state = "disabled";
        }else if (d->isOutOfScope()) {
            state = "out of scope";
        }

        QTreeWidgetItem* item = new QTreeWidgetItem(_tree);
        item->setText(NumColumn,        QString::number(d->number()));
        item->setText(ExpressionColumn, d->expression());
        item->setText(StateColumn,      state);
        item->setText(ScopeColumn,      d->scope());
        item->setText(AddressColumn,    d->address());
        item->setData(NumColumn, Qt::UserRole, d->number());
        item->setTextAlignment(NumColumn, Qt::AlignRight | Qt::AlignVCenter);

        if (selected.contains(d->number())) {
            item->setSelected(true);
        }
    }

    for (int c=0; c<_tree->columnCount()-1; c++) {
        _tree->resizeColumnToContents(c);
    }

    _syncing = false;

    updateButtons();
}

QList<SeerDataDisplayItem*> SeerDataDisplayEditorDialog::selectedDisplays () const {

    QList<SeerDataDisplayItem*> list;

    if (_view.isNull()) {
        return list;
    }

    QSet<int> selected;

    for (auto* item : _tree->selectedItems()) {
        selected.insert(item->data(NumColumn, Qt::UserRole).toInt());
    }

    for (auto* d : _view->displays()) {
        if (selected.contains(d->number())) {
            list.append(d);
        }
    }

    return list;
}

void SeerDataDisplayEditorDialog::updateButtons () {

    bool anyEnabled  = false;
    bool anyDisabled = false;

    QList<SeerDataDisplayItem*> displays = selectedDisplays();

    for (auto* d : displays) {
        if (d->isDisplayDisabled()) {
            anyDisabled = true;
        }else{
            anyEnabled = true;
        }
    }

    _enableButton->setEnabled(anyDisabled);
    _disableButton->setEnabled(anyEnabled);
    _undisplayButton->setEnabled(displays.isEmpty() == false);
}

void SeerDataDisplayEditorDialog::handleSelectionChanged () {

    updateButtons();

    if (_syncing || _view.isNull()) {
        return;
    }

    // Select the same displays in the graph. Out of scope (hidden) ones can't be.
    _syncing = true;

    QList<SeerDataDisplayItem*> displays = selectedDisplays();

    for (auto* d : _view->displays()) {
        d->setSelected(displays.contains(d));
    }

    _syncing = false;
}

void SeerDataDisplayEditorDialog::handleSceneSelectionChanged () {

    if (_syncing || _view.isNull()) {
        return;
    }

    // Select the displays the graph has selected. Out of scope displays are hidden
    // in the graph and can't be selected there, so their rows are left as they are.
    _syncing = true;

    for (int i=0; i<_tree->topLevelItemCount(); i++) {

        QTreeWidgetItem* item   = _tree->topLevelItem(i);
        int              number = item->data(NumColumn, Qt::UserRole).toInt();

        for (auto* d : _view->displays()) {
            if (d->number() == number) {
                if (d->isOutOfScope() == false) {
                    item->setSelected(d->isSelected());
                }
                break;
            }
        }
    }

    _syncing = false;

    updateButtons();
}

void SeerDataDisplayEditorDialog::handleDisplayButton () {

    bool    ok         = false;
    QString expression = QInputDialog::getText(this, "Display", "Expression to display:", QLineEdit::Normal, QString(), &ok);

    if (ok && expression.trimmed() != "") {
        emit displayRequested(expression.trimmed());
    }
}

void SeerDataDisplayEditorDialog::handleEnableButton () {

    if (_view) {
        _view->setDisplaysDisabled(selectedDisplays(), false);
    }
}

void SeerDataDisplayEditorDialog::handleDisableButton () {

    if (_view) {
        _view->setDisplaysDisabled(selectedDisplays(), true);
    }
}

void SeerDataDisplayEditorDialog::handleUndisplayButton () {

    if (_view) {
        _view->removeDisplays(selectedDisplays());
    }
}

