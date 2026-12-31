# The upstream verilog target takes a Scala config class.
ifeq ($(MAKECMDGOALS),verilog)
CONFIG ?= $(CFG_PROJECT).DefaultConfig
else
CONFIG ?= xsai
endif
BUILD_DIR = $(abspath ./build)

RTL_DIR    = $(BUILD_DIR)/rtl
RTL_SUFFIX = sv
TOP_V      = $(RTL_DIR)/SimTop.$(RTL_SUFFIX)
TOP_FIR    = $(RTL_DIR)/SimTop.fir

CHISEL_ARGS = --target-dir $(RTL_DIR) \
              --full-stacktrace       \
              $(MILL_ARGS)

# ZhuJiang uses FullAsyncResetAnnotation, which GRHSIM cannot ingest directly.
ifeq ($(CONFIG),xsai)
CHISEL_TARGET ?= systemverilog
else ifeq ($(GRHSIM),1)
CHISEL_TARGET ?= chirrtl
else
CHISEL_TARGET ?= systemverilog
endif
CHISEL_ARGS += --target $(CHISEL_TARGET)
ifeq ($(CHISEL_TARGET),systemverilog)
CHISEL_ARGS += --split-verilog
endif

ifneq ($(FIRTOOL),)
CHISEL_ARGS += --firtool-binary-path $(abspath $(FIRTOOL))
endif

# Coverage support
ifneq ($(FIRRTL_COVER),)
comma := ,
splitcomma = $(foreach w,$(subst $(comma), ,$1),$(if $(strip $w),$w))
CHISEL_ARGS += $(foreach c,$(call splitcomma,$(FIRRTL_COVER)),--extract-$(c)-cover)
endif

ifeq ($(GSIM),1)
CHISEL_ARGS += --dump-fir --difftest-config G
endif

BOOTROM_DIR = $(abspath ./bootrom)
BOOTROM_SRC = $(BOOTROM_DIR)/bootrom.S
BOOTROM_IMG = $(BOOTROM_DIR)/bootrom.img

$(BOOTROM_IMG): $(BOOTROM_SRC)
	@make -C $(BOOTROM_DIR) all

bootrom: $(BOOTROM_IMG)

SCALA_DIRS = src/main/scala \
  dependencies/XSAICache/src/main/scala/coupledL2 \
  dependencies/XSAICache/src/main/scala/xscache dependencies/utility/src/main/scala
ifneq ($(filter xsai xsai-noLLC,$(CONFIG)),)
SCALA_DIRS += dependencies/XSAISubSys/src/main/scala \
  dependencies/XSAISubSys/dependencies/CUTE/src/main/scala \
  dependencies/XSAISubSys/dependencies/CUTE/cute-fpe/fpe/src/main/scala/top
ifeq ($(CONFIG),xsai)
SIM_MAIN = freechips.rocketchip.system.XsaiZhuJiangMain
ROCKET_MODULE = rocketZhuJiang
ZJ_DIR = dependencies/XSAICache/ZhuJiang
SCALA_DIRS += $(ZJ_DIR)/src/main/scala $(ZJ_DIR)/xs-utils/src/main/scala \
  dependencies/XSAICache/src/main/scala/zhujiang/perf \
  dependencies/XSAICache/src/test/scala/ZhuJiangBridge.scala
else
SIM_MAIN = freechips.rocketchip.system.XsaiCuteMain
ROCKET_MODULE = rocketXsai
endif
else ifeq ($(CONFIG),rocket)
ROCKET_MODULE = rocketL2
SIM_MAIN = freechips.rocketchip.system.RocketL2Main
else ifneq ($(MAKECMDGOALS),verilog)
$(error Unknown CONFIG '$(CONFIG)'. Expected xsai, xsai-noLLC or rocket)
endif
SCALA_FILE := $(shell find $(SCALA_DIRS) -name '*.scala')
ifneq ($(CONFIG),xsai)
SCALA_FILE := $(filter-out src/main/scala/system/RocketZhuJiang.scala,$(SCALA_FILE))
endif
ifeq ($(ROCKET_MODULE),rocketL2)
SCALA_FILE := $(filter-out src/main/scala/xsai/% src/main/scala/system/XsaiTopConfigs.scala,$(SCALA_FILE))
endif

TOP_RTL = $(if $(filter chirrtl,$(CHISEL_TARGET)),$(TOP_FIR),$(TOP_V))

ifeq ($(WITH_DRAMSIM3),1)
ifndef DRAMSIM3_HOME
$(error DRAMSIM3_HOME is not set)
endif
CHISEL_ARGS += --with-dramsim3
endif

ifeq ($(PLDM),1)
ifeq ($(WITH_DRAMSIM3),1)
$(error PLDM=1 requires WITH_DRAMSIM3=0 for the no-DPI memory model)
endif
endif

SIM_MEM_SIZE ?= 8
CHISEL_ARGS += --sim-mem-size=$(SIM_MEM_SIZE)

# FIRRTL and SystemVerilog share generated DiffTest files in the same build directory.
SIM_CONFIG = $(CONFIG)-$(CHISEL_TARGET)-$(SIM_MEM_SIZE)g$(if $(filter 1,$(WITH_DRAMSIM3)),-dramsim3)$(if $(filter 1,$(PLDM)),-pldm)
ifneq ($(SIM_CONFIG),$(file <$(RTL_DIR)/.sim-config))
.PHONY: $(TOP_RTL)
endif

$(TOP_RTL): build.sc Makefile $(SCALA_FILE) $(BOOTROM_IMG)
	mill -i $(ROCKET_MODULE).runMain $(SIM_MAIN) $(CHISEL_ARGS)
	@cp src/main/resources/vsrc/EICG_wrapper.v $(RTL_DIR)
	@sed -i 's/UNOPTFLAT/LATCH/g' $(RTL_DIR)/EICG_wrapper.v
ifeq ($(CHISEL_TARGET),systemverilog)
	@for file in $(RTL_DIR)/*.$(RTL_SUFFIX); do                                  \
		sed -i -e 's/$$fatal/xs_assert_v2(`__FILE__, `__LINE__)/g' "$$file"; \
		sed -i -e "s/\$$error(/\$$fwrite(32\'h80000002, /g" "$$file";        \
	done
endif
	@echo "$(SIM_CONFIG)" > $(RTL_DIR)/.sim-config

sim-verilog: $(TOP_RTL)

DIFFTEST_MAKE_ARGS = CONFIG= WITH_CHISELDB=0 WITH_CONSTANTIN=0 CHISEL_TARGET=$(CHISEL_TARGET)
ifeq ($(GRHSIM),1)
ifeq ($(CHISEL_TARGET),chirrtl)
DIFFTEST_MAKE_ARGS += RTL_INCLUDE="$(strip $(RTL_INCLUDE) $(RTL_DIR))"
endif
endif

emu: sim-verilog
	@$(MAKE) -C difftest emu $(DIFFTEST_MAKE_ARGS)

simv: sim-verilog
	@$(MAKE) -C difftest simv CONFIG= WITH_CHISELDB=0 WITH_CONSTANTIN=0

clean:
	rm -rf $(BUILD_DIR)

bsp:
	mill -i mill.bsp.BSP/install

init:
	git submodule update --init
	git -C dependencies/XSAISubSys submodule update --init dependencies/CUTE
ifeq ($(CONFIG),xsai)
	git -C dependencies/XSAICache submodule update --init ZhuJiang
endif

# Below is the original rocket-chip Makefile
base_dir=$(abspath ./)

MODEL ?= TestHarness
PROJECT ?= freechips.rocketchip.system
CFG_PROJECT ?= $(PROJECT)
MILL ?= mill

verilog:
	cd $(base_dir) && $(MILL) -i emulator[freechips.rocketchip.system.TestHarness,$(CONFIG)].mfccompiler.compile

clean-all: clean
	rm -rf out/
