# Gdb pretty-printers for hellorustvisualizer.rs.
# rustc embeds this file in the executable.
import gdb

class TemperaturePrinter:
    def __init__(self, val):
        self.val = val

    def to_string(self):
        return "%.2f C (visualizer)" % (int(self.val["millikelvin"]) / 1000.0 - 273.15)

# Returns a non-ASCII character on purpose.
class AnglePrinter:
    def __init__(self, val):
        self.val = val

    def to_string(self):
        return "%.1f\u00b0 (visualizer)" % (int(self.val["millidegrees"]) / 1000.0)

def lookup(val):
    name = str(val.type.strip_typedefs())
    if name == "hellorustvisualizer::Temperature":
        return TemperaturePrinter(val)
    if name == "hellorustvisualizer::Angle":
        return AnglePrinter(val)
    return None

gdb.pretty_printers.append(lookup)
