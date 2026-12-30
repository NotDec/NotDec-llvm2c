#ifndef NOTDEC_BACKENDS_SOLIDITY_BODY_BODYBUILDERINTERNAL_H
#define NOTDEC_BACKENDS_SOLIDITY_BODY_BODYBUILDERINTERNAL_H

#include "BodyBuilderContext.h"
#include "notdec-backends/Core/ValueUseAnalysis.h"
#include "notdec-backends/Solidity/BodyBuilder.h"
#include "notdec-backends/Structuring/LLVMFunctionCFGBuilder.h"
#include "notdec-backends/Structuring/RegionSimplifier.h"
#include "notdec-backends/Structuring/StructuralKey.h"
#include "notdec-backends/Structuring/StructurerRegistry.h"

#include <algorithm>
#include <cctype>
#include <cstdlib>
#include <fstream>
#include <map>
#include <memory>
#include <mutex>
#include <optional>
#include <set>
#include <string>
#include <type_traits>
#include <unordered_map>
#include <utility>

#include <llvm/ADT/STLExtras.h>
#include <llvm/ADT/SmallPtrSet.h>
#include <llvm/ADT/SmallString.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Dominators.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/GlobalVariable.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/Metadata.h>
#include <llvm/IR/Module.h>
#include <llvm/Support/FileSystem.h>
#include <llvm/Support/Path.h>


namespace notdec::backend::solidity::detail {

using structuring::BlockId;
using structuring::CFGBlock;
using structuring::InvalidNodeId;
using structuring::LLVMFunctionCFGBuilder;
using structuring::PayloadMaterializeContext;
using structuring::PayloadMaterializeKind;
using structuring::PayloadRef;
using structuring::StructuredCFG;
using structuring::StructuredNode;
using structuring::StructuredNodeKind;
using structuring::StructuredTree;
using structuring::TerminatorKind;
using structuring::VVarId;

using Payload = BodyBuilder::Payload;
using KnownEventParam = BodyBuilder::KnownEventParam;
using KnownEventSpec = BodyBuilder::KnownEventSpec;
using KnownCustomErrorParam = BodyBuilder::KnownCustomErrorParam;
using KnownCustomErrorSpec = BodyBuilder::KnownCustomErrorSpec;
using IndicatorVarNameMap = std::map<std::uint32_t, std::string>;



// The trailing "recover remaining body" marker means the rendered statements
// may not cover the whole function.  Control reaches the exit when the last
// rendered block's CFG terminator is Return/Unreachable on every path, and the
// structurer emits a Goto node for branches it could not structure.  Use those
// two facts instead of the last printed statement, because a recovered
// assignment is not terminal even though the implicit Solidity return after it
// is.
struct BodyCompletion {
  bool HasGoto = false;
  bool ReachesExit = false;
};


struct StorageContainerShape {
  bool IsMapping = false;
  bool IsArray = false;
  bool IsDynamicArray = false;
  bool IsStaticArray = false;
};


struct PackedBitRange {
  unsigned Offset = 0;
  unsigned Width = 0;
};



// Low-level escapes for the remaining environment/state opcodes that have no
// high-level Solidity form.  evm2llvm passes the EVM pop order straight through
// and each of these mirrors a same-named Yul builtin argument for argument, so
// the table only needs the word-argument count: everything before it is one of
// the runtime handles the generated Solidity does not declare.
struct EvmBuiltinEscape {
  llvm::StringRef Callee;
  llvm::StringRef Intrinsic;
  unsigned Words;
};


struct SignedExprState {
  std::unordered_map<const Expression *, std::optional<unsigned>> Widths;
  std::unordered_map<const Expression *, bool> Signed;
};

PayloadRef addPayload(std::vector<BodyBuilder::Payload> &Payloads,
                      BodyBuilder::Payload Payload);
ExprPtr makeExpr(ExpressionNode Node);
BlockPtr makeBlock(Block BlockValue);
Statement makeStmt(StatementNode Node);
Statement commentStmt(std::string Text);
bool isIdentifierChar(char C);
bool isIdentifierName(llvm::StringRef Name);
std::string copiedVVarName(llvm::StringRef SourceName, VVarId Copy);
std::string replaceIdentifierText(
    std::string Text,
    const std::vector<std::pair<std::string, std::string>> &Copies);
NamedArgument rewriteNamedArgument(
    const NamedArgument &Arg,
    const std::vector<std::pair<std::string, std::string>> &Copies);
std::vector<ExprPtr> rewriteExprs(
    const std::vector<ExprPtr> &Exprs,
    const std::vector<std::pair<std::string, std::string>> &Copies);
std::vector<NamedArgument> rewriteNamedArguments(
    const std::vector<NamedArgument> &Args,
    const std::vector<std::pair<std::string, std::string>> &Copies);
Expression rewriteExpression(
    const Expression &Expr,
    const std::vector<std::pair<std::string, std::string>> &Copies);
ExprPtr rewriteExpr(
    const ExprPtr &Expr,
    const std::vector<std::pair<std::string, std::string>> &Copies);
BlockPtr rewriteBlockPtr(
    const BlockPtr &Body,
    const std::vector<std::pair<std::string, std::string>> &Copies);
StmtPtr rewriteStmtPtr(
    const StmtPtr &Stmt,
    const std::vector<std::pair<std::string, std::string>> &Copies);
Statement rewriteStatement(
    const Statement &Stmt,
    const std::vector<std::pair<std::string, std::string>> &Copies);
BodyBuilder::Payload replaceIdentifiers(
    const BodyBuilder::Payload &Payload,
    const std::vector<std::pair<std::string, std::string>> &Copies);
std::string expressionDebugText(const Expression &Expr);
std::string exprDebugText(const ExprPtr &Expr);
std::string payloadDebugText(const std::vector<BodyBuilder::Payload> &Payloads,
                             PayloadRef Ref);
const Expression *payloadExpression(
    const std::vector<BodyBuilder::Payload> &Payloads, PayloadRef Ref);
ExprPtr conditionExpr(const std::vector<BodyBuilder::Payload> &Payloads,
                      const StructuredNode &Node);
const Statement *payloadStatement(const std::vector<BodyBuilder::Payload> &Payloads,
                                  PayloadRef Ref);
bool isUnconditionalExitStatement(const Statement &Stmt);
bool isTerminalStatement(const Statement &Stmt);
BodyCompletion analyzeBodyCompletion(const StructuredCFG &Cfg,
                                     const StructuredTree &Tree,
                                     structuring::NodeId Id);
const Statement *soleNonCommentStatement(const BlockPtr &Branch);
std::optional<llvm::StringRef> invertedComparisonOperator(llvm::StringRef Op);
ExprPtr negateConditionExpr(const ExprPtr &Condition);
std::optional<RequireStatement>
guardRevertRequire(const BlockPtr &Branch, const ExprPtr &Condition);
std::string solidityStringLiteral(llvm::StringRef Text);
void renderStructuredNode(const StructuredTree &Tree,
                          const std::vector<BodyBuilder::Payload> &Payloads,
                          structuring::NodeId Id,
                          Block &Out,
                          bool InLoop = false,
                          const IndicatorVarNameMap *IndicatorNames = nullptr);
std::string llvmValueDebugName(const llvm::Value &V, llvm::StringRef Prefix);
std::optional<llvm::APInt> constantIntValue(const llvm::Value *V);
std::optional<llvm::APInt>
uniformCallsiteConstantArg(const llvm::Value *V);
bool isAllOnesConstant(const llvm::Value *V);
bool isZeroConstant(const llvm::Value *V);
std::optional<llvm::APInt> constantIntToPtrValue(const llvm::Value *V);
std::optional<ExprPtr> evmEnvBuiltinExpr(llvm::StringRef Name);
std::string formatInteger(const llvm::APInt &Value);
std::optional<llvm::StringRef> binaryOperatorText(unsigned Opcode);
std::optional<llvm::StringRef> logicalOperatorText(unsigned Opcode);
std::optional<llvm::StringRef>
icmpPredicateText(llvm::CmpInst::Predicate Predicate);
unsigned icmpPredicatePrecedence(llvm::CmpInst::Predicate Predicate);
std::optional<unsigned> logicalOperatorPrecedence(unsigned Opcode);
std::optional<unsigned> binaryOperatorPrecedence(unsigned Opcode);
std::optional<llvm::StringRef> evmBinaryOperatorText(llvm::StringRef Name);
unsigned evmBinaryOperatorPrecedence(llvm::StringRef Name);
std::optional<llvm::StringRef> evmShiftOperatorText(llvm::StringRef Name);
std::optional<std::string> evmSignExtendType(const llvm::Value *ByteIndex);
std::optional<llvm::StringRef> evmTernaryBuiltinName(llvm::StringRef Name);
const llvm::Value *bitwiseNotOperand(const llvm::BinaryOperator &Op);
bool rightOperandNeedsSamePrecedenceParentheses(llvm::StringRef Operator);
bool leftOperandNeedsSamePrecedenceParentheses(llvm::StringRef Operator);
bool isRenderedHelperCall(const llvm::CallBase &Call);
bool isTraceNonClobberingCall(const llvm::CallBase &Call);
bool isStorageReadCall(const llvm::CallBase &Call);
bool isStateReadIntrinsic(const llvm::CallBase &Call);
bool isSideEffectingEvmIntrinsic(const llvm::CallBase &Call);
bool isStorageMutatingInstruction(const llvm::Instruction &I);
const llvm::Instruction *
finalUseThroughSingleUseCasts(const llvm::Instruction &Inst);
bool hasInterveningSideEffectBeforeSoleUse(const llvm::Instruction &Inst);
bool valueNeedsMaterialization(const llvm::Value &V);
bool hasRewriteHiddenMetadata(const llvm::Instruction &I);
bool isPureArithmeticMaterializationCall(const llvm::CallBase &Call);
bool isDoubleWeightMaterializationCall(const llvm::Instruction &I);
bool isMultiWordStructType(const llvm::Type *Type);
std::optional<ExprPtr> renderedHelperCallExpr(const llvm::CallBase &Call);
const StorageSlotInfo *storageSlotInfoForValue(const llvm::Value &V);
const StorageSlotInfo *storageSlotInfoForRef(const llvm::Value &V);
std::shared_ptr<StorageTypeShape> storageShapeForRef(const llvm::Value &V);
StorageContainerShape storageContainerShapeForRef(const llvm::Value &V);
bool rendersAsContainerStateVariable(const ExprPtr &Expr);
std::optional<ExprPtr> storageSlotAddressExpr(const llvm::Value &V);
std::optional<PackedBitRange> parsePackedBitRange(const llvm::CallBase &Call);
ExprPtr makePackedLoadExpr(ExprPtr Load, PackedBitRange Range);
std::optional<ExprPtr> makeEvmSloadExpr(const llvm::Value &SlotRef);
std::optional<ExprPtr> storageHelperExpr(const llvm::CallBase &Call);
std::optional<ExprPtr> storageRefExpr(const llvm::Value &V);
std::optional<unsigned>
matchCalldataArgumentIndex(const llvm::Value &V);
std::optional<unsigned> parseUnsignedDecimal(llvm::StringRef Text);
bool isWordLikeParameter(llvm::StringRef Name);
std::optional<ExprPtr> annotatedAbiArgumentExpr(const llvm::Instruction &I);
std::optional<ExprPtr> annotatedAbiLengthExpr(const llvm::Instruction &I);
bool isCalldataBasePointer(const llvm::Value &V);
bool dependsOnPointerAddress(const llvm::Value &V);
const llvm::Value *memoryOffsetOfPointer(const llvm::Value *Pointer);
bool isHostAllocationPointer(const llvm::Value *V);
std::optional<ExprPtr> allocBaseForPointer(const llvm::Value *Ptr);
std::optional<ExprPtr> allocBaseExpr(const llvm::Value &V);
std::optional<ExprPtr> evmBuiltinEscapeExpr(const llvm::CallBase &Call);
std::optional<ExprPtr> evmCallEscapeExpr(const llvm::CallBase &Call);
std::optional<ExprPtr> evmCopyEscapeExpr(const llvm::CallBase &Call);
std::optional<ExprPtr> allocationSizeExpr(const llvm::CallBase &Call);
std::optional<ExprPtr> memoryAddressExpr(const llvm::Value *Ptr);
void collectMemoryBaseRoots(
    const llvm::Value *V,
    llvm::SmallPtrSetImpl<const llvm::Value *> &Out,
    unsigned Depth = 0);
std::uint64_t unboundedReserveBytes(const llvm::CallBase &Call);
bool isLowLevelMemoryLoad(const llvm::LoadInst &Load);
const std::string *allocLocalName(const llvm::Value *Ptr);
std::optional<ExprPtr> rawMemoryLoadExpr(const llvm::LoadInst &Load);
ExprPtr makeEvmMloadExpr(ExprPtr OffsetExpr, std::uint64_t ByteOff);
std::optional<ExprPtr> allocPointerAddressExpr(const llvm::Value *Ptr,
                                               unsigned Depth = 0);
std::optional<ExprPtr> rawAllocLoadExpr(const llvm::LoadInst &Load);
std::optional<ExprPtr> rawCalldataLoadExpr(const llvm::LoadInst &Load);
bool isMsgSenderExpr(const ExprPtr &Expr);
bool isAddressTypedIdentifier(const ExprPtr &Expr);
bool isAddressValuedExpr(const ExprPtr &Expr);
bool isAddressPayableValuedExpr(const ExprPtr &Expr);
bool isBoolReturnType();
bool isBoolValuedExpr(const ExprPtr &Expr);
ExprPtr wordCastAddressExpr(ExprPtr Expr);
ExprPtr makeAddressExpr(ExprPtr Expr);
ExprPtr makeAddressPayableExpr(ExprPtr Expr);
ExprPtr wordReturnExpr(ExprPtr Expr, const llvm::Value &Stored,
                       unsigned SlotIndex = 0);
std::optional<std::vector<ExprPtr>>
multiWordReturnElements(const llvm::Value &V, std::size_t Count,
                        unsigned Depth = 0);
std::optional<ExprPtr> multiWordReturnExpr(const llvm::Value &V);
std::optional<unsigned> signedIntegerTypeWidth(llvm::StringRef Name);
std::optional<unsigned> combineSignedWidths(const ExprPtr &Left,
                                            std::optional<unsigned> LeftWidth,
                                            const ExprPtr &Right,
                                            std::optional<unsigned> RightWidth);
std::optional<unsigned> signedIntegerExprWidthImpl(const ExprPtr &Expr,
                                                   SignedExprState &State);
bool isSignedIntegerExprImpl(const ExprPtr &Expr, SignedExprState &State);
std::optional<unsigned> signedIntegerExprWidth(const ExprPtr &Expr);
bool isSignedIntegerExpr(const ExprPtr &Expr);
bool isPlainDecimalLiteralExpr(const ExprPtr &Expr);
ExprPtr signedWordExpr(ExprPtr Expr, const llvm::Value &Operand,
                       bool KeepPlainDecimalLiteral = false);
ExprPtr wordOperandExpr(ExprPtr Expr, const llvm::Value &Operand,
                        bool AllowSigned = false);
bool isComparisonOperator(llvm::StringRef Operator);
bool needsWordOperandCast(llvm::StringRef Operator);
bool isUnresolvedExpr(const ExprPtr &Expr);
ExprPtr wordifyOperandImpl(ExprPtr Expr,
                           std::unordered_map<const Expression *, ExprPtr> &Memo);
ExprPtr wordifyOperand(ExprPtr Expr);
bool expressionContainsUnresolvedValue(
    const Expression &Expr,
    llvm::SmallPtrSet<const Expression *, 32> &Visited);
bool containsUnresolvedValueImpl(
    const ExprPtr &Expr,
    llvm::SmallPtrSet<const Expression *, 32> &Visited);
bool expressionContainsUnresolvedValue(const Expression &Expr);
bool containsUnresolvedValue(const ExprPtr &Expr);
void collectUnresolvedTexts(const ExprPtr &Expr,
                            std::vector<std::string> &Out);
bool payloadStatementHasRecoveryGap(const Statement &Stmt);
bool payloadBlockHasRecoveryGap(const Block &Body);
bool payloadExpressionHasSideEffect(const Expression &Expr);
bool payloadStatementHasSideEffect(const Statement &Stmt);
bool payloadExpressionHasObservableSideEffect(const Expression &Expr);
bool payloadStatementHasObservableSideEffect(const Statement &Stmt);
bool containsBareDynamicValueImpl(
    const ExprPtr &Expr,
    llvm::SmallPtrSet<const Expression *, 32> &Visited);
bool containsBareDynamicValue(const ExprPtr &Expr);
ExprPtr makeBinaryExpr(ExprPtr Left, llvm::StringRef Operator, ExprPtr Right,
                       unsigned Precedence);
ExprPtr makeZeroCompareExpr(const llvm::Value &V, llvm::StringRef Operator);
std::vector<ExprPtr> callArgExprs(const llvm::CallBase &Call);
std::optional<llvm::APInt> evalConstantWord(const llvm::Value *V,
                                            unsigned Depth = 0);
bool isLowBitMaskValue(const llvm::APInt &Mask, unsigned &Width);
std::optional<unsigned> unsignedExprBitWidth(const ExprPtr &Expr);
std::optional<ExprPtr>
foldRedundantLowBitMaskExpr(ExprPtr Value, const llvm::APInt &Mask);
bool exprContainsRole(const ExprPtr &Expr, ArithExprRole Role);
void wrapUncheckedStatements(Block &Body);
bool needsSignedWidthBridge(const ExprPtr &Expr, llvm::StringRef TargetType);
ExprPtr valueExprImpl(const llvm::Value &V, llvm::StringRef FallbackName);
ExprPtr valueExpr(const llvm::Value &V, llvm::StringRef FallbackName = "ret0");
const llvm::Value *ptrToIntPointerValue(const llvm::Value *V);
const llvm::Value *findStoredValueBeforeReturn(
    const llvm::CallBase &Call, const llvm::Value *StorePointer,
    const llvm::StoreInst **OutStore = nullptr);
const llvm::Value *findAllocatedSingleWordReturnValue(
    const llvm::CallBase &Call, const llvm::StoreInst **OutStore = nullptr);
std::optional<std::uint64_t>
storeOffsetFromReturnBase(const llvm::Value *Pointer, const llvm::Value *BasePtr,
                          const llvm::Value *BaseInt);
const llvm::Value *findReturnBufferStoreBefore(
    const llvm::CallBase &Call, const llvm::Value *BasePtr,
    const llvm::Value *BaseInt, std::uint64_t BufferOffset,
    const llvm::StoreInst **OutStore = nullptr);
std::optional<Statement>
formatSingleWordReturn(const llvm::CallBase &Call,
                       std::set<const llvm::StoreInst *> *ConsumedStores =
                           nullptr);
std::optional<std::vector<Statement>>
formatMultiWordReturn(const llvm::CallBase &Call,
                      std::set<const llvm::StoreInst *> *ConsumedStores =
                          nullptr);
std::optional<Statement> formatRawReturnEscape(const llvm::CallBase &Call);
std::optional<Statement>
formatDynamicStringBytesReturn(const llvm::CallBase &Call);
std::optional<ExprPtr>
renderOutlinedArgumentValue(const llvm::Value *Value,
                            const StorageSlotMap *StorageSlots,
                            const HelperRenderMap *Helpers);
std::optional<Statement>
formatPackedStorageStore(const llvm::CallBase &Call);
std::optional<Statement>
formatStorageStore(const llvm::CallBase &Call);
std::optional<Statement> formatStorageStoreEscape(const llvm::CallBase &Call);
std::optional<Statement> formatSelfDestruct(const llvm::CallBase &Call);
bool nameIsTaken(llvm::StringRef Name,
                 const ParameterTypeMap *ParameterTypes,
                 const std::vector<std::string> *ArgumentNames,
                 const StorageSlotMap *StorageSlots);
const std::string *demotedSlotName(const llvm::Value *Pointer);
bool demotedSlotStoresRecovered(const llvm::Value &Slot);
bool isDemotedSlotCandidate(const llvm::AllocaInst &Alloca);
const std::vector<std::string> *
demotedStructSlotNames(const llvm::Value *Pointer);
bool demotedStructSlotStoresRecovered(const llvm::Value &Slot,
                                      std::size_t Count);
bool isDemotedStructSlotCandidate(const llvm::AllocaInst &Alloca);
std::string demotedSlotLocalName(const llvm::AllocaInst &Alloca,
                                 unsigned &TempCount,
                                 const ParameterTypeMap *ParameterTypes,
                                 const std::vector<std::string> *ArgumentNames,
                                 const StorageSlotMap *StorageSlots,
                                 std::set<std::string> &ReservedNames);
void dumpStructuredTree(const structuring::StructuredTree &Tree,
                        structuring::NodeId Id, unsigned Depth);
Block readBody(const llvm::Function &F,
                            const StorageSlotMap *StorageSlots,
                            const std::vector<std::string> *ArgumentNames,
                            const ParameterTypeMap *ParameterTypes,
                            const std::vector<std::string> *ReturnTypes,
                            const EventParamTypeMap *EventParamTypes,
                            const HelperRenderMap *Helpers,
                            bool IsPayable = false);
void stripTrailingVoidReturn(Block &Body);
bool blockIsFullyRecovered(const Block &Body);
BodyBuilder::Payload rewriteCopiedDephicationVVars(
    const Payload &Payload,
    const std::vector<std::pair<std::string, std::string>> &Copies);
Block
renderStructuredBody(const structuring::StructuredTree &Tree,
                     const std::vector<Payload> &Payloads,
                     const IndicatorVarNameMap *IndicatorNames = nullptr);
std::optional<std::string>
getStringMetadata(const llvm::Instruction &I,
                               llvm::StringRef Kind);
std::vector<std::string> resolveEventSignaturesPaths();
// Query an explicit priority-ordered list of external .facts files and return
// the raw signature value (e.g. "Name(type1,type2)") before parsing.
std::optional<std::string> lookupExternalEventSignatureValue(
    const std::vector<std::string> &ResolvedPaths,
    const std::string &TopicHex);
bool isFixedScalarAbiType(llvm::StringRef Type);
bool isDynamicAbiType(llvm::StringRef Type);
bool isSupportedDynamicEventAbiType(llvm::StringRef Type);
bool knownEventHasDynamicData(const BodyBuilder::KnownEventSpec &Spec);
bool eventTypeNeedsMemoryLocation(llvm::StringRef Type);
std::optional<unsigned> eventDataWordCount(const llvm::CallBase &Call);
enum class ConstSlotOverlap { ExactMatch, Disjoint, Clobber };
ConstSlotOverlap classifyConstSlotStore(const llvm::StoreInst &Store,
                                        std::uint64_t SlotStart,
                                        std::uint64_t SlotBytes);
bool isFreeMemoryPointerDerived(const llvm::Value *V, unsigned Depth = 0);
std::optional<const llvm::Value *>
resolveConst64LoadStoredValue(const llvm::LoadInst &Load);
bool resolveEventDataRange(const llvm::Instruction &I,
                           ExprPtr &OffsetExpr, ExprPtr &LengthExpr,
                           bool PreserveState = false);
std::optional<BodyBuilder::KnownEventSpec>
lookupKnownEvent(const llvm::Instruction &I);
std::optional<BodyBuilder::KnownCustomErrorSpec>
lookupKnownCustomError(const llvm::Instruction &I);
std::optional<std::string>
getEventName(const llvm::Instruction &I, llvm::StringRef Kind);
std::vector<ExprPtr>
getEventTopicArguments(const llvm::Instruction &I);
Statement formatRevertStatement(
    const llvm::Instruction &I, llvm::StringRef Kind,
    std::set<const llvm::StoreInst *> *ConsumedStores = nullptr);
std::optional<Statement> formatEvmRevertEscape(
    const llvm::CallBase &Call, bool EmptyKind = false);
Statement formatEventStatement(
    const llvm::Instruction &I, llvm::StringRef Kind,
    std::set<const llvm::StoreInst *> *ConsumedStores = nullptr);
std::string sanitizeIdentifier(llvm::StringRef Name);

std::optional<BodyBuilder::KnownEventSpec> lookupKnownEventTable(
    const std::string &TopicHex, unsigned IndexedCount,
    std::optional<unsigned> ConstDataWords);
std::optional<BodyBuilder::KnownEventSpec> lookupExternalEventSignature(
    const std::string &TopicHex, unsigned IndexedCount,
    std::optional<unsigned> ConstDataWords);
std::optional<BodyBuilder::KnownCustomErrorSpec> lookupKnownCustomErrorTable(
    llvm::StringRef Normalized);

// Decode a constant ABI-encoded single non-indexed string/bytes event payload
// from the stores feeding an evm_log buffer.  Returns nullopt unless the
// offset=32 word, the length word and every padded payload word are constant
// stores relative to the log buffer base.
std::optional<std::string> decodeConstSingleDynamicEventLiteral(
    const llvm::Instruction &I,
    std::optional<unsigned> ExpectedDataWords = std::nullopt,
    std::vector<const llvm::StoreInst *> *UsedStores = nullptr);
bool isPrintableUtf8EventString(llvm::StringRef Text);

// Match the strict single-slot storage string/bytes getter shapes (solc
// legacy 2-loop and via-ir 1-loop + outlined ABI helper) and fold them into a
// clean `return __evm_sload_string(S);` / `return __evm_sload_bytes(S);` body
// while preserving entry guard requires.  Returns nullopt when any part of the
// function does not match the strictly verified shape.
std::optional<Block> tryFoldStorageBytesReturn(
    const llvm::Function &F,
    const std::vector<std::string> *ReturnTypes,
    bool IsPayable);

} // namespace notdec::backend::solidity::detail

#endif // NOTDEC_BACKENDS_SOLIDITY_BODY_BODYBUILDERINTERNAL_H
