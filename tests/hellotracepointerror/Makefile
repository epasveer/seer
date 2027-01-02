# Regression test for tracepoint insert errors.
# Builds the real Seer sources (moc/uic included), so the actual widgets
# are exercised. Built and run manually, like tests/hellopathnorm.
.PHONY: all clean
all: hellotracepointerror

CXX     = g++
SRC_DIR = ../../src
BUILD   = build
QT_PKGS = Qt6Core Qt6Widgets Qt6Gui Qt6Charts Qt6PrintSupport Qt6Svg
QT_LIBS = $(shell pkg-config --libs $(QT_PKGS))
QT_BIN  = $(shell pkg-config --variable=libexecdir Qt6Core)
MOC     = $(shell command -v moc 2>/dev/null || echo $(QT_BIN)/moc)
UIC     = $(shell command -v uic 2>/dev/null || echo $(QT_BIN)/uic)
RCC     = $(shell command -v rcc 2>/dev/null || echo $(QT_BIN)/rcc)

QT_CFLAGS   = $(shell pkg-config --cflags $(QT_PKGS))
QT_INCLUDES = $(shell pkg-config --cflags-only-I $(QT_PKGS))

CXXFLAGS = -fPIC -std=c++17 -DQT_DISABLE_DEPRECATED_UP_TO=0x060300 \
           -I$(BUILD) -I$(SRC_DIR) $(QT_CFLAGS)

SOURCES = $(filter-out $(SRC_DIR)/seergdb.cpp $(SRC_DIR)/seerutl_test.cpp,$(wildcard $(SRC_DIR)/*.cpp))
MOC_HDRS = $(shell grep -l Q_OBJECT $(SRC_DIR)/*.h)
UIS      = $(wildcard $(SRC_DIR)/*.ui)

UI_HEADERS = $(patsubst $(SRC_DIR)/%.ui,$(BUILD)/ui_%.h,$(UIS))
MOC_SRCS   = $(patsubst $(SRC_DIR)/%.h,$(BUILD)/moc_%.cpp,$(MOC_HDRS))
OBJECTS    = $(patsubst $(SRC_DIR)/%.cpp,$(BUILD)/%.o,$(SOURCES)) \
             $(patsubst $(BUILD)/%.cpp,$(BUILD)/%.o,$(MOC_SRCS)) \
             $(BUILD)/qrc_resource.o $(BUILD)/hellotracepointerror.o

$(BUILD):
	mkdir -p $@

$(BUILD)/moc_%.cpp: $(SRC_DIR)/%.h | $(BUILD)
	$(MOC) $(QT_INCLUDES) -I$(SRC_DIR) $(abspath $<) -o $@

$(BUILD)/ui_%.h: $(SRC_DIR)/%.ui | $(BUILD)
	$(UIC) $(abspath $<) -o $@

$(BUILD)/qrc_resource.cpp: $(SRC_DIR)/resource.qrc | $(BUILD)
	$(RCC) -name resource $(abspath $<) -o $@

$(BUILD)/%.o: $(SRC_DIR)/%.cpp $(UI_HEADERS) | $(BUILD)
	$(CXX) $(CXXFLAGS) -c $< -o $@

$(BUILD)/moc_%.o: $(BUILD)/moc_%.cpp $(UI_HEADERS) | $(BUILD)
	$(CXX) $(CXXFLAGS) -c $< -o $@

$(BUILD)/qrc_resource.o: $(BUILD)/qrc_resource.cpp | $(BUILD)
	$(CXX) $(CXXFLAGS) -c $< -o $@

$(BUILD)/hellotracepointerror.o: hellotracepointerror.cpp $(UI_HEADERS) | $(BUILD)
	$(CXX) $(CXXFLAGS) -c $< -o $@

hellotracepointerror: $(OBJECTS)
	$(CXX) -o $@ $(OBJECTS) $(QT_LIBS)

.PHONY: clean
clean:
	rm -rf $(BUILD) hellotracepointerror
