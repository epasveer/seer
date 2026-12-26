// SPDX-FileCopyrightText: 2021 Ernie Pasveer <epasveer@att.net>
//
// SPDX-License-Identifier: GPL-3.0-or-later

#pragma once
#include "QStringPair.h"
#include <QtCharts/QChartView>
#include <QtWidgets/QListWidgetItem>
#include <QtGui/QColor>
#include <QtGui/QIcon>
#include <QtGui/QPixmap>
#include <QtCore/QString>
#include <QtCore/QStringList>
#include <QtCore/QMap>
#include <QtCore/Qt>

// 1. A helper macro that accepts an argument and stringifies it.
#define STRINGIFY_HELPER(x) #x

// 2. The main macro that forces expansion of 'x' before passing it to the helper.
#define STRINGIFY(x) STRINGIFY_HELPER(x)

namespace Seer {

    QString                     version                     ();

    QString                     filterBareNewLines          (const QString& str);
    QString                     filterEscapes               (const QString& str);
    QStringList                 filterEscapes               (const QStringList& strings);
    bool                        isFilteredGdbError          (const QString& text, bool hasId);
    QString                     normalizeSourcePath         (const QString& path);
    QString                     normalizeFileKey            (const QString& path);
    QString                     expandTabs                  (const QString& str, int tabwidth, bool morph);
    QString                     expandEnv                   (const QString& str, bool* ok = nullptr);
    QStringList                 parse                       (const QString& str, const QString& search, QChar startBracket, QChar endBracket, bool includeSearch);
    QString                     parseFirst                  (const QString& str, const QString& search, QChar startBracket, QChar endBracket, bool includeSearch);
    QString                     parseFirst                  (const QString& str, const QString& search, bool includeSearch);
    bool                        hasBookends                 (const QString& str, QChar startBracket, QChar endBracket);
    QString                     filterBookends              (const QString& str, QChar startBracket, QChar endBracket);
    QStringList                 filterBookends              (const QStringList& strings, QChar startBracket, QChar endBracket);
    QString                     splitFormatSuffix           (const QString& expression, QString& format);
    QStringList                 parseCommaList              (const QString& str);
    QStringList                 parseCommaList              (const QString& str, QChar startBracket, QChar endBracket);
    QStringList                 parseArray                  (const QString& parentName, const QString& str);
    QMap<QString,QString>       createKeyValueMap           (const QStringList& list, QChar separator);
    QStringPair                 parseNameValue              (const QString& str, QChar separator);
    QList<QStringPair>          splitMI                     (const QString& text);
    QMap<QString,QString>       mapMI                       (const QString& text);
    QString                     quoteChars                  (const QString& str, const QString& chars);
    QStringList                 quoteChars                  (const QStringList& strings, const QString& chars);
    QString                     varObjParent                (const QString& str);
    bool                        matchesWildcard             (const QStringList& regexpatterns, const QString& string);
    bool                        hasWildcards                (const QString& str);
    QString                     elideText                   (const QString& str, Qt::TextElideMode mode, int length);
    QStringList                 split                       (const QString& str);
    QString                     unescape                    (const QString& str);
    int                         createID                    ();
    unsigned char               ebcdicToAscii               (unsigned char byte);
    unsigned char               ucharToAscii                (unsigned char byte);
    QString                     ucharToHex                  (const QVector<quint8>& bytes, int from, int count);
    QString                     ucharToOctal                (const QVector<quint8>& bytes, int from, int count);
    QString                     ucharToAscii                (const QVector<quint8>& bytes, int from, int count);
    QString                     ucharToUShort               (const QVector<quint8>& bytes, int from, int count);
    QString                     ucharToShort                (const QVector<quint8>& bytes, int from, int count);
    QString                     ucharToUInt                 (const QVector<quint8>& bytes, int from, int count);
    QString                     ucharToInt                  (const QVector<quint8>& bytes, int from, int count);
    QString                     ucharToULong                (const QVector<quint8>& bytes, int from, int count);
    QString                     ucharToLong                 (const QVector<quint8>& bytes, int from, int count);
    QString                     ucharToFloat                (const QVector<quint8>& bytes, int from, int count);
    QString                     ucharToDouble               (const QVector<quint8>& bytes, int from, int count);
    int                         typeBytes                   (const QString& type);
    bool                        readFile                    (const QString& filename, QStringList& lines);
    void                        printStackTrace             ();
    bool                        isFileExistNotify           (const QString& filename);
    bool                        isDirExistNotify            (const QString& dirname);

    void                        setIconColorTheme           (const QString& colorTheme);
    const QString&              iconColorTheme              ();
    void                        colorizeAllIcons            (QWidget* parent, const QString& colorTheme, const QSize& size = QSize(32,32));
    void                        colorizeListWidgetItemIcon  (QListWidgetItem* item, const QString& colorTheme, const QSize& size = QSize(32,32));
    bool                        isAutoColorThemeDark        ();
    void                        colorizeChartViewItem       (QChartView* item, const QString& colorTheme);
    QIcon                       colorizeIcon                (const QIcon& icon, const QString& colorTheme, const QSize& size = QSize(32,32));
    QIcon                       colorizeIcon                (const QIcon& icon, const QColor& color, const QSize& size = QSize(32,32));
}

