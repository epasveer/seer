// Self-checking regression test for Seer::parse.
//
// Feeds it MI records in the form gdb sends them. The values have brackets,
// quotes, and backslashes. Exit code 0 = all checks passed.
//
// Build : make

#include "SeerUtl.h"
#include <QtCore/QString>
#include <QtCore/QStringList>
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

// The names (or numbers) of the entries, to see that none are lost.
static QString fields (const QStringList& entries, const QString& field) {

    QStringList list;

    for (const auto& entry : entries) {
        list.append(Seer::parseFirst(entry, field, '"', '"', false));
    }

    return list.join(' ');
}

int main () {

    // Locals. The program has:  char open = '{'; const char* rest = "2}}"; const char* quote = "\"]"; int n = 1;
    {
        QString text = R"(^done,variables=[{name="open",value="123 '{'"},{name="rest",value="0x402010 \"2}}\""},{name="quote",value="0x402014 \"\\\"]\""},{name="n",value="1"}])";

        QStringList list = Seer::parse(Seer::parseFirst(text, "variables=", '[', ']', false), "", '{', '}', false);

        check("locals, all there", fields(list, "name="), "open rest quote n");
        check("locals, value",     Seer::filterEscapes(Seer::parseFirst(list.value(1), "value=", '"', '"', false)), R"(0x402010 "2}}")");
    }

    // The frame of a stopped program. An argument has more closing brackets than opening ones.
    {
        QString text = R"(*stopped,reason="breakpoint-hit",disp="keep",bkptno="1",frame={addr="0x0000000000401156",func="number",args=[{name="p",value="0x402009 \"1,\\\"b\\\":{\\\"c\\\":2}}\""},{name="sum",value="0x7fffffffd9f4"}],file="json.c",fullname="/tmp/json.c",line="11",arch="i386:x86-64"},thread-id="1",stopped-threads="all",core="4")";

        QString frame = Seer::filterEscapes(Seer::parseFirst(text, "frame=", '{', '}', false));

        check("stopped, fullname", Seer::parseFirst(frame, "fullname=", '"', '"', false), "/tmp/json.c");
        check("stopped, line",     Seer::parseFirst(frame, "line=",     '"', '"', false), "11");
    }

    // The arguments of all frames.
    {
        QString text = R"(^done,stack-args=[frame={level="0",args=[{name="c",value="93 ']'"},{name="n",value="1"}]},frame={level="1",args=[{name="s",value="0x402004 \"[\""}]},frame={level="2",args=[]}])";

        QStringList list = Seer::parse(text, "frame=", '{', '}', false);

        check("arguments, all frames", fields(list, "level="), "0 1 2");
        check("arguments, frame 0",    fields(Seer::parse(Seer::parseFirst(list.value(0), "args=", '[', ']', false), "", '{', '}', false), "name="), "c n");
    }

    // Breakpoints with a bracket in the condition.
    {
        QString text = R"(^done,BreakpointTable={nr_rows="2",nr_cols="6",hdr=[{width="7",alignment="-1",col_name="number",colhdr="Num"}],body=[bkpt={number="1",type="breakpoint",thread-groups=["i1"],cond="*p == '{'",times="0"},bkpt={number="2",type="breakpoint",thread-groups=["i1"],times="0"}]})";

        check("breakpoints, all there", fields(Seer::parse(text, "bkpt=", '{', '}', false), "number="), "1 2");
    }

    // Quoted values. An escaped backslash doesn't escape the quote that follows it.
    {
        check("quoted, quotes",    Seer::parseFirst(R"(name="s",value="\"a\"",line="1")", "value=", '"', '"', false), R"(\"a\")");
        check("quoted, backslash", Seer::parseFirst(R"(dir="C:\\tmp\\",line="1")",        "dir=",   '"', '"', false), R"(C:\\tmp\\)");
    }

    std::cout << (g_failures == 0 ? "All checks passed." : "Some checks failed.") << std::endl;

    return (g_failures == 0 ? 0 : 1);
}
