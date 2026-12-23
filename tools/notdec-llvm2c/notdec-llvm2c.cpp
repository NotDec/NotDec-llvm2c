#include <iostream>
#include <optional>
#include <string>
#include <cctype>

#include <llvm/Analysis/CGSCCPassManager.h>
#include <llvm/Analysis/LoopAnalysisManager.h>
#include <llvm/IR/LLVMContext.h>
#include <llvm/IR/Module.h>
#include <llvm/IRReader/IRReader.h>
#include <llvm/Passes/PassBuilder.h>
#include <llvm/Passes/StandardInstrumentations.h>
#include <llvm/Support/CommandLine.h>
#include <llvm/Support/Debug.h>
#include <llvm/Support/SourceMgr.h>
#include <llvm/Support/raw_ostream.h>

#include "notdec-llvm2c/Interface.h"
#include "notdec-llvm2c/StructuringDriver.h"
#include "notdec-llvm2c/Utils.h"

using namespace llvm;
using namespace notdec::llvm2c;

#include "Commandlines.def"

static cl::opt<std::string>
    inputFilename(cl::Positional, cl::desc("<input file>"),
                  cl::value_desc("input LLVM IR file, either .ll or .bc path."),
                  cl::Required, cl::cat(NotdecLLVM2CCat));

static cl::opt<std::string> outputFilename("o", cl::desc("Specify output path"),
                                           cl::value_desc("output.c"),
                                           cl::Optional,
                                           cl::cat(NotdecLLVM2CCat));

static cl::opt<std::string> cfgInspect(
    "cfg-inspect",
    cl::desc("Inspect one function's StructuredCFG/RegionView and print "
             "Mermaid/DOT plus Blocks & Conditions and current structured C."),
    cl::init(""), cl::value_desc("function"), cl::Optional,
    cl::cat(NotdecLLVM2CCat));
static cl::opt<std::string> cfgCheck(
    "cfg-check",
    cl::desc("Verify a Skeleton DSL file against one function's CFG with "
             "CF-GKAT (EQUIVALENT/MISMATCH)."),
    cl::init(""), cl::value_desc("function"), cl::Optional,
    cl::cat(NotdecLLVM2CCat));
static cl::opt<std::string> cfgApply(
    "cfg-apply",
    cl::desc("Verify a Skeleton DSL file, then update structuring.json."),
    cl::init(""), cl::value_desc("function"), cl::Optional,
    cl::cat(NotdecLLVM2CCat));
static cl::opt<std::string> cfgBlock(
    "cfg-block",
    cl::desc("Target block id (N, B<N> or structured_block_<N>) for "
             "--cfg-inspect/--cfg-check/--cfg-apply."),
    cl::init(""), cl::value_desc("uint_or_structured_block_N"), cl::Optional,
    cl::cat(NotdecLLVM2CCat));
static cl::opt<unsigned> cfgExpand(
    "cfg-expand",
    cl::desc("Expand the selected region view up this many parent regions."),
    cl::init(0), cl::value_desc("uint"), cl::Optional,
    cl::cat(NotdecLLVM2CCat));
static cl::opt<std::string> cfgFormat(
    "cfg-format", cl::desc("RegionView graph format: mermaid or dot."),
    cl::init("mermaid"), cl::value_desc("mermaid|dot"), cl::Optional,
    cl::cat(NotdecLLVM2CCat));
static cl::opt<bool> cfgFoldClean(
    "cfg-fold-clean",
    cl::desc("Fold clean single-entry/single-exit child regions to R<id>."),
    cl::init(true), cl::Optional, cl::cat(NotdecLLVM2CCat));
static cl::opt<std::string> cfgSkeleton(
    "cfg-skeleton",
    cl::desc("Skeleton DSL file used by --cfg-check/--cfg-apply."),
    cl::init(""), cl::value_desc("skeleton.dsl"), cl::Optional,
    cl::cat(NotdecLLVM2CCat));

static bool parseCfgBlockText(const std::string &Text, unsigned &Out,
                              std::string &Error) {
  llvm::StringRef Value(Text);
  Value = Value.trim();
  if (Value.consume_front("structured_block_")) {
  } else if (Value.consume_front("block_")) {
  } else if (Value.size() > 1 && (Value[0] == 'B' || Value[0] == 'b') &&
             std::isdigit(static_cast<unsigned char>(Value[1]))) {
    Value = Value.substr(1);
  }
  unsigned long long Parsed = 0;
  if (Value.empty() || Value.getAsInteger(10, Parsed) ||
      Parsed >= static_cast<unsigned long long>(
                    notdec::backend::structuring::InvalidBlockId)) {
    Error = "invalid --cfg-block value '" + Text + "'";
    return false;
  }
  Out = static_cast<unsigned>(Parsed);
  return true;
}

std::string getSuffix(std::string fname) {
  std::size_t ind = fname.find_last_of('.');
  if (ind != std::string::npos) {
    return fname.substr(ind);
  }
  return std::string();
}

// https://llvm.org/docs/ProgrammersManual.html#the-llvm-debug-macro-and-debug-option
// initialize function for the fine-grained debug info with DEBUG_TYPE and the
// -debug-only option
namespace llvm {
void initDebugOptions();
}

int main(int argc, char *argv[]) {
  // parse cmdline
  cl::ParseCommandLineOptions(argc, argv,
                              "NotDec llvm to C decompiler backend: Translates "
                              "LLVM IR or bytecode file into C file.\n");
  // initDebugOptions();

  int CfgModeCount = 0;
  if (!cfgInspect.empty()) {
    ++CfgModeCount;
  }
  if (!cfgCheck.empty()) {
    ++CfgModeCount;
  }
  if (!cfgApply.empty()) {
    ++CfgModeCount;
  }
  if (CfgModeCount > 1) {
    llvm::errs() << "Error: specify only one of --cfg-inspect, --cfg-check, "
                    "--cfg-apply\n";
    return 2;
  }
  if (CfgModeCount == 1) {
    InteractiveStructuringRequest Req;
    Req.InputPath = inputFilename;
    Req.BaseOpts = getLLVM2COptions();
    Req.ExpandLevel = cfgExpand;
    Req.FoldClean = cfgFoldClean;
    Req.Format = cfgFormat;
    Req.SkeletonPath = cfgSkeleton;
    Req.ConfigPath = std::string(structuringConfig.getValue());
    Req.PreviewPath = outputFilename;
    if (!cfgInspect.empty()) {
      Req.RequestMode = InteractiveStructuringRequest::Mode::Inspect;
      Req.FunctionName = cfgInspect;
    } else if (!cfgCheck.empty()) {
      Req.RequestMode = InteractiveStructuringRequest::Mode::Check;
      Req.FunctionName = cfgCheck;
    } else {
      Req.RequestMode = InteractiveStructuringRequest::Mode::Apply;
      Req.FunctionName = cfgApply;
    }
    if (!cfgBlock.empty()) {
      std::string Error;
      unsigned Block = 0;
      if (!parseCfgBlockText(cfgBlock, Block, Error)) {
        llvm::errs() << "Error: " << Error << "\n";
        return 2;
      }
      Req.TargetBlock = Block;
    }
    return runInteractiveStructuring(Req, llvm::outs(), llvm::errs());
  }

  std::string inSuffix = getSuffix(inputFilename);
  llvm::LLVMContext Ctx;
  std::unique_ptr<llvm::Module> module;
  if (inSuffix.size() == 0) {
    std::cout << "no extension for input file. exiting." << std::endl;
    return 0;
  } else if (inSuffix == ".ll" || inSuffix == ".bc") {
    std::cout << "Loading LLVM IR: " << inputFilename << std::endl;
    SMDiagnostic Err;
    module = parseIRFile(inputFilename, Err, Ctx);
    // TODO: enable optimization?
    if (module.get() == nullptr) {
      Err.print("IR parsing failed: ", errs());
      return 0;
    }
  } else {
    std::cout << "unknown extension " << inSuffix << " for input file. exiting."
              << std::endl;
    return 0;
  }

  std::string outSuffix = getSuffix(outputFilename);
  if (outSuffix == ".ll") {
    std::error_code EC;
    llvm::raw_fd_ostream os(outputFilename, EC);
    if (EC) {
      std::cerr << "Cannot open output file." << std::endl;
      std::cerr << EC.message() << std::endl;
      std::abort();
    }
    module->print(os, nullptr);
    std::cout << "IR dumped to " << outputFilename << std::endl;
  } else if (outSuffix == ".c") {
    std::error_code EC;
    llvm::raw_fd_ostream os(outputFilename, EC);
    if (EC) {
      std::cerr << "Cannot open output file." << std::endl;
      std::cerr << EC.message() << std::endl;
      std::abort();
    }

    // Create the analysis managers.
    LoopAnalysisManager LAM;
    FunctionAnalysisManager FAM;
    CGSCCAnalysisManager SCCAM;
    ModuleAnalysisManager MAM;

    // add instrumentations.
    PassInstrumentationCallbacks PIC;
    StandardInstrumentations SI(Ctx, ::llvm::DebugFlag, false,
                                PrintPassOptions{.SkipAnalyses = true});
    SI.registerCallbacks(PIC, &MAM);

    PassBuilder PB(nullptr, PipelineTuningOptions(), std::nullopt, &PIC);

    // Register all the basic analyses with the managers.
    PB.registerModuleAnalyses(MAM);
    PB.registerCGSCCAnalyses(SCCAM);
    PB.registerFunctionAnalyses(FAM);
    PB.registerLoopAnalyses(LAM);
    PB.crossRegisterProxies(LAM, FAM, SCCAM, MAM);

    try {
      notdec::llvm2c::decompileModule(*module, MAM, os, getLLVM2COptions());
    } catch (const StructuringDriverError &Error) {
      llvm::errs() << "Error: " << Error.what() << "\n";
      return 1;
    }
    std::cout << "Decompilation result: " << outputFilename << std::endl;
  }

  return 0;
}
