// SPDX-FileCopyrightText: 2021 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#include "SeerArray3DVisualizerWidget.h"
#include "SeerHelpPageDialog.h"
#include "SeerUtl.h"
#include <QtWidgets/QMessageBox>
#if QT_VERSION >= QT_VERSION_CHECK(6, 6, 3)
#include <QtGui/QGuiApplication>
#include <QtGui/QStyleHints>
#endif
#include <QtCore/QRegularExpression>
#include <QtCore/QSettings>
#include <QtCore/QDebug>
#include <QtGlobal>

SeerArray3DVisualizerWidget::SeerArray3DVisualizerWidget (QWidget* parent) : QWidget(parent) {

    // Set up UI.
    setupUi(this);

    // Gather the per-axis widgets so the three rows share one code path.
    _rows[XAxis] = AxisRow{ xVariableNameLineEdit, xVariableAddressLineEdit, xArrayLengthLineEdit, xArrayOffsetLineEdit, xArrayStrideLineEdit, xArrayDisplayFormatComboBox, xRefreshToolButton, 0, 0, 0, 0, 0 };
    _rows[YAxis] = AxisRow{ yVariableNameLineEdit, yVariableAddressLineEdit, yArrayLengthLineEdit, yArrayOffsetLineEdit, yArrayStrideLineEdit, yArrayDisplayFormatComboBox, yRefreshToolButton, 0, 0, 0, 0, 0 };
    _rows[ZAxis] = AxisRow{ zVariableNameLineEdit, zVariableAddressLineEdit, zArrayLengthLineEdit, zArrayOffsetLineEdit, zArrayStrideLineEdit, zArrayDisplayFormatComboBox, zRefreshToolButton, 0, 0, 0, 0, 0 };

    for (int a=0; a<SeerArray3DWidget::AxisCount; a++) {

        AxisRow& row = _rows[a];

        row.variableId = Seer::createID();
        row.memoryId   = Seer::createID();
        row.lengthId   = Seer::createID();
        row.offsetId   = Seer::createID();
        row.strideId   = Seer::createID();
    }

    // Setup the widgets
    setWindowTitle("Seer Array 3D Visualizer");
    setAttribute(Qt::WA_DeleteOnClose);

    {
        SeerArray3DWidget::BulkUpdate bulk(arrayTableWidget);

        for (int a=0; a<SeerArray3DWidget::AxisCount; a++) {
            _rows[a].formatComboBox->setCurrentIndex(0);
            _rows[a].nameLineEdit->enableReturnPressedOnClear();
            handleFormatChanged(a, 0);
        }
    }

    styleComboBox->setCurrentIndex(QChart3DWidget::SurfaceStyle);
    layoutComboBox->setCurrentIndex(QChart3DWidget::AutoLayout);
    gridOrderComboBox->setCurrentIndex(QChart3DWidget::YMajorOrder);
    colorMapComboBox->setCurrentIndex(QChart3DWidget::ViridisColorMap);
    contoursComboBox->setCurrentIndex(QChart3DWidget::NoContours);
    viewComboBox->setCurrentIndex(QChart3DWidget::IsometricView);

    chartWidget->setChartStyle(QChart3DWidget::SurfaceStyle);
    chartWidget->setContourLevels(contourLevelsSpinBox->value());
    chartWidget->setColorScale(colorScaleCheckBox->isChecked());
    chartWidget->setDarkTheme(isDarkTheme());

    handleLayoutChanged(chartWidget->layoutDescription());

    updateStyleControls();

    // Connect things.
    for (int a=0; a<SeerArray3DWidget::AxisCount; a++) {

        AxisRow& row = _rows[a];

        QObject::connect(row.refreshToolButton, &QToolButton::clicked,                                  this, [this, a]() { refresh(a); });
        QObject::connect(row.nameLineEdit,      &SeerHistoryLineEdit::returnPressed,                    this, [this, a]() { handleNameEdit(a); });
        QObject::connect(row.nameLineEdit,      &SeerHistoryLineEdit::editingFinished,                  this, [this, a]() { handleNameEdit(a); });
        QObject::connect(row.lengthLineEdit,    &SeerHistoryLineEdit::returnPressed,                    this, [this, a]() { refresh(a); });
        QObject::connect(row.lengthLineEdit,    &SeerHistoryLineEdit::editingFinished,                  this, [this, a]() { handleLengthEdit(a); });
        QObject::connect(row.offsetLineEdit,    &SeerHistoryLineEdit::returnPressed,                    this, [this, a]() { refresh(a); });
        QObject::connect(row.offsetLineEdit,    &SeerHistoryLineEdit::editingFinished,                  this, [this, a]() { handleOffsetEdit(a); });
        QObject::connect(row.strideLineEdit,    &SeerHistoryLineEdit::returnPressed,                    this, [this, a]() { refresh(a); });
        QObject::connect(row.strideLineEdit,    &SeerHistoryLineEdit::editingFinished,                  this, [this, a]() { handleStrideEdit(a); });
        QObject::connect(row.formatComboBox,    QOverload<int>::of(&QComboBox::currentIndexChanged),    this, [this, a](int index) { handleFormatChanged(a, index); });
    }

    QObject::connect(arrayTableWidget,              &SeerArray3DWidget::dataChanged,                           this,         &SeerArray3DVisualizerWidget::handleDataChanged);
    QObject::connect(chartWidget,                   &QChart3DWidget::layoutChanged,                         this,         &SeerArray3DVisualizerWidget::handleLayoutChanged);
    QObject::connect(splitter,                      &QSplitter::splitterMoved,                                 this,         &SeerArray3DVisualizerWidget::handleSplitterMoved);
    QObject::connect(helpToolButton,                &QToolButton::clicked,                                     this,         &SeerArray3DVisualizerWidget::handleHelpButton);
    QObject::connect(titleLineEdit,                 &SeerHistoryLineEdit::returnPressed,                       this,         &SeerArray3DVisualizerWidget::handleTitleLineEdit);
    QObject::connect(titleLineEdit,                 &SeerHistoryLineEdit::editingFinished,                     this,         &SeerArray3DVisualizerWidget::handleTitleLineEdit);
    QObject::connect(styleComboBox,                 QOverload<int>::of(&QComboBox::currentIndexChanged),       this,         &SeerArray3DVisualizerWidget::handleStyleComboBox);
    QObject::connect(layoutComboBox,                QOverload<int>::of(&QComboBox::currentIndexChanged),       this,         &SeerArray3DVisualizerWidget::handleLayoutComboBox);
    QObject::connect(gridOrderComboBox,             QOverload<int>::of(&QComboBox::currentIndexChanged),       this,         &SeerArray3DVisualizerWidget::handleGridOrderComboBox);
    QObject::connect(colorMapComboBox,              QOverload<int>::of(&QComboBox::currentIndexChanged),       this,         &SeerArray3DVisualizerWidget::handleColorMapComboBox);
    QObject::connect(contoursComboBox,              QOverload<int>::of(&QComboBox::currentIndexChanged),       this,         &SeerArray3DVisualizerWidget::handleContoursComboBox);
    QObject::connect(contourLevelsSpinBox,          QOverload<int>::of(&QSpinBox::valueChanged),               this,         &SeerArray3DVisualizerWidget::handleContourLevelsSpinBox);
    QObject::connect(dropLinesCheckBox,             &QCheckBox::clicked,                                       this,         &SeerArray3DVisualizerWidget::handleDropLinesCheckBox);
    QObject::connect(projectionsCheckBox,           &QCheckBox::clicked,                                       this,         &SeerArray3DVisualizerWidget::handleProjectionsCheckBox);
    QObject::connect(colorScaleCheckBox,            &QCheckBox::clicked,                                       this,         &SeerArray3DVisualizerWidget::handleColorScaleCheckBox);
    QObject::connect(viewComboBox,                  QOverload<int>::of(&QComboBox::activated),                 this,         &SeerArray3DVisualizerWidget::handleViewComboBox);
    QObject::connect(resetViewToolButton,           &QToolButton::clicked,                                     this,         &SeerArray3DVisualizerWidget::handleResetViewButton);
    QObject::connect(printPushButton,               &QPushButton::clicked,                                     chartWidget,  &QChart3DWidget::printChart);
#if QT_VERSION >= QT_VERSION_CHECK(6, 6, 3)
    QObject::connect(QGuiApplication::styleHints(), &QStyleHints::colorSchemeChanged,                          this,         &SeerArray3DVisualizerWidget::handleThemeChanged);
#endif

    // Colorize icons for theme.
    Seer::colorizeAllIcons(this, Seer::iconColorTheme());

    // Restore window settings.
    readSettings();
}

SeerArray3DVisualizerWidget::~SeerArray3DVisualizerWidget () {
}

void SeerArray3DVisualizerWidget::setVariableName (int axis, const QString& name) {

    if (axis < 0 || axis >= SeerArray3DWidget::AxisCount) {
        return;
    }

    AxisRow& row = _rows[axis];

    row.nameLineEdit->setText(name);

    updateWindowTitle();

    if (row.nameLineEdit->text() == "") {

        row.addressLineEdit->setText("");
        row.lengthLineEdit->setText("");
        row.offsetLineEdit->setText("");
        row.strideLineEdit->setText("");

        arrayTableWidget->setData(axis, "deleted", 0);

        return;
    }

    // Coalesce this variable's setup into a single table rebuild.
    SeerArray3DWidget::BulkUpdate bulk(arrayTableWidget);

    setVariableAddress(axis, "");

    // Clear old contents.
    arrayTableWidget->setData(axis, name, new SeerArrayWidget::DataStorageArray(QByteArray()));

    applyOffsetAndStride(axis);

    // Send signal to get variable address.
    emit evaluateVariableExpression(row.variableId, row.nameLineEdit->text());
}

QString SeerArray3DVisualizerWidget::variableName (int axis) const {
    return _rows[axis].nameLineEdit->text();
}

void SeerArray3DVisualizerWidget::setVariableAddress (int axis, const QString& address) {

    QLineEdit* lineEdit = _rows[axis].addressLineEdit;

    if (address == "") {
        lineEdit->setText("");
        return;
    }

    bool          ok     = false;
    unsigned long offset = address.toULong(&ok, 10);

    if (ok == false) {
        offset = address.toULong(&ok, 16);
    }

    if (ok) {
        lineEdit->setText(QString("0x%1").arg(offset, 0, 16, QLatin1Char('0')));
    }else{
        lineEdit->setText("not an address");
    }
}

QString SeerArray3DVisualizerWidget::variableAddress (int axis) const {
    return _rows[axis].addressLineEdit->text();
}

void SeerArray3DVisualizerWidget::setVariableLength (int axis, const QString& length) {
    _rows[axis].lengthLineEdit->setText(length);
}

QString SeerArray3DVisualizerWidget::variableLength (int axis) const {
    return _rows[axis].lengthLineEdit->text();
}

void SeerArray3DVisualizerWidget::setVariableOffset (int axis, const QString& offset) {
    _rows[axis].offsetLineEdit->setText(offset);
}

QString SeerArray3DVisualizerWidget::variableOffset (int axis) const {
    return _rows[axis].offsetLineEdit->text();
}

void SeerArray3DVisualizerWidget::setVariableStride (int axis, const QString& stride) {
    _rows[axis].strideLineEdit->setText(stride);
}

QString SeerArray3DVisualizerWidget::variableStride (int axis) const {
    return _rows[axis].strideLineEdit->text();
}

void SeerArray3DVisualizerWidget::applyOffsetAndStride (int axis) {

    AxisRow& row = _rows[axis];
    bool     ok;

    if (row.offsetLineEdit->text() != "") {
        arrayTableWidget->setAddressOffset(axis, row.offsetLineEdit->text().toULong(&ok));
        if (ok == false) {
            qWarning() << "Invalid string for address offset." << row.offsetLineEdit->text();
        }
    }else{
        arrayTableWidget->setAddressOffset(axis, 0);
    }

    if (row.strideLineEdit->text() != "") {
        arrayTableWidget->setAddressStride(axis, row.strideLineEdit->text().toULong(&ok));
        if (ok == false) {
            qWarning() << "Invalid string for address stride." << row.strideLineEdit->text();
        }
    }else{
        arrayTableWidget->setAddressStride(axis, 1);
    }
}

void SeerArray3DVisualizerWidget::handleText (const QString& text) {

    static const QRegularExpression valueResponse  = QRegularExpression("^([0-9]+)\\^done,value=");
    static const QRegularExpression memoryResponse = QRegularExpression("^([0-9]+)\\^done,memory=");
    static const QRegularExpression errorResponse  = QRegularExpression("^([0-9]+)\\^error,msg=");

    if (text.contains(valueResponse)) {

        // 11^done,value="1"
        // 11^done,value="0x7fffffffd538"

        int id = text.section('^', 0,0).toInt();

        for (int a=0; a<SeerArray3DWidget::AxisCount; a++) {

            AxisRow& row = _rows[a];

            if (id == row.variableId) {

                QString value_text = Seer::parseFirst(text, "value=", '"', '"', false);
                QString address    = "";

                // Look for an address in the value, then a plain number.
                static const QRegularExpression hexRe("0[xX][0-9a-fA-F]+");
                static const QRegularExpression numRe("[0-9]+");

                QRegularExpressionMatch match = hexRe.match(value_text);

                if (match.hasMatch()) {
                    address = match.captured();
                }else{
                    match = numRe.match(value_text);
                    if (match.hasMatch()) {
                        address = match.captured();
                    }
                }

                // Set the variable address and read the memory there.
                setVariableAddress(a, address);

                readMemory(a);

            }else if (id == row.lengthId) {

                setVariableLength(a, Seer::parseFirst(text, "value=", '"', '"', false));
                refresh(a);

            }else if (id == row.offsetId) {

                setVariableOffset(a, Seer::parseFirst(text, "value=", '"', '"', false));
                refresh(a);

            }else if (id == row.strideId) {

                setVariableStride(a, Seer::parseFirst(text, "value=", '"', '"', false));
                refresh(a);
            }
        }

    }else if (text.contains(memoryResponse)) {

        // 3^done,memory=[{begin="0x0000000000613e70",offset="0x0000000000000000",end="0x0000000000613e71",contents="00"}]

        int id = text.section('^', 0,0).toInt();

        for (int a=0; a<SeerArray3DWidget::AxisCount; a++) {

            if (id != _rows[a].memoryId) {
                continue;
            }

            QString     memory_text = Seer::parseFirst(text, "memory=", '[', ']', false);
            QStringList range_list  = Seer::parse(memory_text, "", '{', '}', false);

            // Take just the first range.
            if (range_list.isEmpty()) {
                break;
            }

            QString contents_text = Seer::parseFirst(range_list.first(), "contents=", '"', '"', false);

            // Convert hex string to byte array.
            QByteArray array = QByteArray::fromHex(contents_text.toLatin1());

            SeerArray3DWidget::BulkUpdate bulk(arrayTableWidget);

            arrayTableWidget->setData(a, arrayTableWidget->label(a), new SeerArrayWidget::DataStorageArray(array));

            applyOffsetAndStride(a);

            break;
        }

    }else if (text.contains(errorResponse)) {

        // 12^error,msg="No symbol \"return\" in current context."
        // 3^error,msg="Unable to read memory."

        int     id       = text.section('^', 0,0).toInt();
        QString msg_text = Seer::filterEscapes(Seer::parseFirst(text, "msg=", false));

        for (int a=0; a<SeerArray3DWidget::AxisCount; a++) {

            AxisRow& row = _rows[a];

            if (id == row.variableId) {

                row.addressLineEdit->setText(Seer::filterEscapes(Seer::parseFirst(text, "msg=", '"', '"', false)));

            }else if (id == row.memoryId) {

                if (msg_text != "") {
                    QMessageBox::warning(this, "Error.", msg_text);
                }

            }else if (id == row.lengthId || id == row.offsetId || id == row.strideId) {

                QMessageBox::warning(this, "Error.", msg_text);

                SeerHistoryLineEdit* lineEdit = (id == row.lengthId) ? row.lengthLineEdit : (id == row.offsetId) ? row.offsetLineEdit : row.strideLineEdit;

                lineEdit->setText("");
                lineEdit->setFocus();
            }
        }

    // At a stopping point, refresh. Skip the "exited" reasons: the program
    // is gone and reading the arrays would fail with a memory error.
    }else if (text.startsWith("*stopped,reason=\"") && text.startsWith("*stopped,reason=\"exited") == false) {

        if (autoRefreshCheckBox->isChecked()) {
            for (int a=0; a<SeerArray3DWidget::AxisCount; a++) {
                refresh(a);
            }
        }

    }else{
        // Ignore anything else.
    }
}

void SeerArray3DVisualizerWidget::refresh (int axis) {

    AxisRow& row = _rows[axis];

    if (row.nameLineEdit->text() == "") {
        return;
    }

    // Re-evaluate the variable's address first: it may have changed since the
    // last stop. The answer then reads the memory at the fresh address.
    emit evaluateVariableExpression(row.variableId, row.nameLineEdit->text());
}

void SeerArray3DVisualizerWidget::readMemory (int axis) {

    AxisRow& row     = _rows[axis];
    QString  address = row.addressLineEdit->text();

    // A null address can't be read (a std::vector before its construction,
    // for example). Keep the "0x0" visible but don't ask gdb.
    if (address == "" || address == "not an address" || address == "0x0") {
        return;
    }

    int bytes = row.lengthLineEdit->text().toInt() * Seer::typeBytes(row.formatComboBox->currentText());

    // Nothing to read yet (no length).
    if (bytes <= 0) {
        return;
    }

    emit evaluateMemoryExpression(row.memoryId, address, bytes);
}

void SeerArray3DVisualizerWidget::handleNameEdit (int axis) {

    setVariableName(axis, _rows[axis].nameLineEdit->text());
}

void SeerArray3DVisualizerWidget::handleLengthEdit (int axis) {

    if (variableLength(axis) == "") {
        return;
    }

    emit evaluateVariableExpression(_rows[axis].lengthId, variableLength(axis));
}

void SeerArray3DVisualizerWidget::handleOffsetEdit (int axis) {

    if (variableOffset(axis) == "") {
        return;
    }

    emit evaluateVariableExpression(_rows[axis].offsetId, variableOffset(axis));
}

void SeerArray3DVisualizerWidget::handleStrideEdit (int axis) {

    if (variableStride(axis) == "") {
        return;
    }

    emit evaluateVariableExpression(_rows[axis].strideId, variableStride(axis));
}

void SeerArray3DVisualizerWidget::handleFormatChanged (int axis, int index) {

    static const SeerArrayWidget::ArrayMode modes[] = {
        SeerArrayWidget::Int16ArrayMode,
        SeerArrayWidget::Int32ArrayMode,
        SeerArrayWidget::Int64ArrayMode,
        SeerArrayWidget::UInt16ArrayMode,
        SeerArrayWidget::UInt32ArrayMode,
        SeerArrayWidget::UInt64ArrayMode,
        SeerArrayWidget::Float32ArrayMode,
        SeerArrayWidget::Float64ArrayMode
    };

    if (index >= 0 && index < (int)(sizeof(modes)/sizeof(modes[0]))) {
        arrayTableWidget->setArrayMode(axis, modes[index]);
    }

    refresh(axis);
}

void SeerArray3DVisualizerWidget::handleHelpButton () {

    SeerHelpPageDialog* help = new SeerHelpPageDialog;
    help->loadFile(":/seer/resources/help/Array3DVisualizer.md");
    help->show();
    help->raise();
}

void SeerArray3DVisualizerWidget::handleDataChanged () {

    QString labels[SeerArray3DWidget::AxisCount];

    for (int a=0; a<SeerArray3DWidget::AxisCount; a++) {

        labels[a] = SeerArray3DWidget::axisName(a);

        if (arrayTableWidget->size(a) > 0) {
            labels[a] += ": " + arrayTableWidget->label(a);
        }
    }

    chartWidget->setAxisLabels(labels[XAxis], labels[YAxis], labels[ZAxis]);
    chartWidget->setData(arrayTableWidget->arrayValues(XAxis), arrayTableWidget->arrayValues(YAxis), arrayTableWidget->arrayValues(ZAxis));
}

void SeerArray3DVisualizerWidget::handleLayoutChanged (const QString& description) {

    layoutDescriptionLineEdit->setText(description);
    layoutDescriptionLineEdit->setCursorPosition(0);
    layoutDescriptionLineEdit->setToolTip(description);
}

void SeerArray3DVisualizerWidget::updateWindowTitle () {

    QStringList names;

    for (int a=0; a<SeerArray3DWidget::AxisCount; a++) {
        if (_rows[a].nameLineEdit->text() != "") {
            names << _rows[a].nameLineEdit->text();
        }
    }

    if (names.isEmpty()) {
        setWindowTitle("Seer Array 3D Visualizer");
    }else{
        setWindowTitle("Seer Array 3D Visualizer - '" + names.join("', '") + "'");
    }
}

void SeerArray3DVisualizerWidget::updateStyleControls () {

    int  style     = styleComboBox->currentIndex();
    bool pointLike = style == QChart3DWidget::ScatterStyle || style == QChart3DWidget::LineStyle;
    bool heatMap   = style == QChart3DWidget::HeatMapStyle;

    dropLinesCheckBox->setEnabled(pointLike);
    projectionsCheckBox->setEnabled(heatMap == false);
    viewComboBox->setEnabled(heatMap == false);
    resetViewToolButton->setEnabled(true);
    gridOrderComboBox->setEnabled(layoutComboBox->currentIndex() != QChart3DWidget::ScatteredLayout);
}

void SeerArray3DVisualizerWidget::handleTitleLineEdit () {

    chartWidget->setTitle(titleLineEdit->text());
}

void SeerArray3DVisualizerWidget::handleStyleComboBox (int index) {

    chartWidget->setChartStyle((QChart3DWidget::ChartStyle)index);

    updateStyleControls();
}

void SeerArray3DVisualizerWidget::handleLayoutComboBox (int index) {

    chartWidget->setDataLayout((QChart3DWidget::DataLayout)index);

    updateStyleControls();
}

void SeerArray3DVisualizerWidget::handleGridOrderComboBox (int index) {

    chartWidget->setGridOrder((QChart3DWidget::GridOrder)index);
}

void SeerArray3DVisualizerWidget::handleColorMapComboBox (int index) {

    chartWidget->setColorMap((QChart3DWidget::ColorMap)index);
}

void SeerArray3DVisualizerWidget::handleContoursComboBox (int index) {

    chartWidget->setContourMode((QChart3DWidget::ContourMode)index);
}

void SeerArray3DVisualizerWidget::handleContourLevelsSpinBox (int value) {

    chartWidget->setContourLevels(value);
}

void SeerArray3DVisualizerWidget::handleDropLinesCheckBox () {

    chartWidget->setDropLines(dropLinesCheckBox->isChecked());
}

void SeerArray3DVisualizerWidget::handleProjectionsCheckBox () {

    chartWidget->setProjections(projectionsCheckBox->isChecked());
}

void SeerArray3DVisualizerWidget::handleColorScaleCheckBox () {

    chartWidget->setColorScale(colorScaleCheckBox->isChecked());
}

void SeerArray3DVisualizerWidget::handleViewComboBox (int index) {

    chartWidget->setViewPreset((QChart3DWidget::ViewPreset)index);
}

void SeerArray3DVisualizerWidget::handleResetViewButton () {

    viewComboBox->setCurrentIndex(QChart3DWidget::IsometricView);

    chartWidget->resetView();
}

bool SeerArray3DVisualizerWidget::isDarkTheme () const {

    const QString& theme = Seer::iconColorTheme();

    if (theme == "dark") {
        return true;
    }

    if (theme == "auto") {
        return Seer::isAutoColorThemeDark();
    }

    return false;
}

void SeerArray3DVisualizerWidget::handleThemeChanged () {

    // Colorize icons for theme.
    Seer::colorizeAllIcons(this, Seer::iconColorTheme());

    // And the chart.
    chartWidget->setDarkTheme(isDarkTheme());
}

void SeerArray3DVisualizerWidget::writeSettings () {

    QSettings settings;

    settings.beginGroup("array3dvisualizerwindow"); {
        settings.setValue("size", size());
        settings.setValue("splitter", splitter->saveState());
    } settings.endGroup();
}

void SeerArray3DVisualizerWidget::readSettings () {

    QSettings settings;

    settings.beginGroup("array3dvisualizerwindow"); {
        resize(settings.value("size", QSize(1200, 700)).toSize());

        // The table needs little room. Give most of it to the chart.
        if (settings.contains("splitter")) {
            splitter->restoreState(settings.value("splitter").toByteArray());
        }else{
            splitter->setSizes(QList<int>() << 300 << 900);
        }
    } settings.endGroup();
}

void SeerArray3DVisualizerWidget::resizeEvent (QResizeEvent* event) {

    writeSettings();

    QWidget::resizeEvent(event);
}

void SeerArray3DVisualizerWidget::handleSplitterMoved (int pos, int index) {

    Q_UNUSED(pos);
    Q_UNUSED(index);

    writeSettings();
}

