// Focused tests for external .facts event signature lookup:
//   - large (>256 KiB) canonical sorted mmap-backed binary search;
//   - topic normalization parity between small/Map and large/Sorted paths;
//   - duplicate keys use first-entry-wins and trim CRLF/trailing spaces;
//   - unsorted/non-canonical large files fall back to full map loading;
//   - runtime non-canonical line discovered mid-search triggers fallback;
//   - empty/no-trailing-newline/trailing-blank-line and 256 KiB boundaries;
//   - multi-file priority and cache refresh on stat fingerprint changes.

#include "BodyBuilderInternal.h"

#include <algorithm>
#include <chrono>
#include <cstdint>
#include <cstdio>
#include <filesystem>
#include <fstream>
#include <optional>
#include <random>
#include <string>
#include <system_error>
#include <vector>

#include <llvm/Support/raw_ostream.h>

namespace {

using notdec::backend::solidity::detail::lookupExternalEventSignatureValue;

int Failures = 0;
int Passed = 0;

void checkBool(const std::string &Name, bool Cond) {
  if (!Cond) {
    llvm::errs() << "FAIL: " << Name << "\n";
    ++Failures;
  } else {
    ++Passed;
  }
}

void checkString(const std::string &Name,
                 const std::optional<std::string> &Got,
                 const std::string &Expected) {
  if (!Got.has_value() || *Got != Expected) {
    llvm::errs() << "FAIL: " << Name << ": got "
                 << (Got.has_value() ? ("'" + *Got + "'") : std::string("<none>"))
                 << " expected '" << Expected << "'\n";
    ++Failures;
  } else {
    ++Passed;
  }
}

void checkNone(const std::string &Name,
               const std::optional<std::string> &Got) {
  if (Got.has_value()) {
    llvm::errs() << "FAIL: " << Name << ": expected no match, got '" << *Got
                 << "'\n";
    ++Failures;
  } else {
    ++Passed;
  }
}

struct TempDir {
  std::filesystem::path Path;

  explicit TempDir(const std::string &Tag) {
    std::mt19937_64 Rng(
        static_cast<std::uint64_t>(
            std::chrono::steady_clock::now().time_since_epoch().count()) ^
        std::random_device{}());
    Path = std::filesystem::temp_directory_path() /
           ("notdec-solidity-event-table-" + Tag + "-" +
            std::to_string(Rng()));
    std::filesystem::create_directories(Path);
  }

  ~TempDir() {
    std::error_code EC;
    std::filesystem::remove_all(Path, EC);
  }

  std::string File(const std::string &Name) const {
    return (Path / Name).string();
  }
};

void writeFile(const std::string &Path, const std::string &Content) {
  std::ofstream Out(Path, std::ios::binary | std::ios::trunc);
  Out.write(Content.data(), static_cast<std::streamsize>(Content.size()));
  checkBool("write " + Path, static_cast<bool>(Out));
}

void bumpMtime(const std::string &Path) {
  std::error_code EC;
  const auto Current = std::filesystem::last_write_time(Path, EC);
  checkBool("read mtime " + Path, !EC);
  if (EC) {
    return;
  }
  std::filesystem::last_write_time(Path, Current + std::chrono::seconds(1),
                                   EC);
  checkBool("bump mtime " + Path, !EC);
}

std::string hex16(std::uint64_t Value) {
  char Buf[17];
  std::snprintf(Buf, sizeof(Buf), "%016llx",
                static_cast<unsigned long long>(Value));
  return std::string(Buf);
}

// 64 lowercase hex chars: leading zeros + 16 hex digits of Value.
std::string keyLower(std::uint64_t Value) {
  return std::string(48, '0') + hex16(Value);
}

std::string toUpper(std::string S) {
  for (char &C : S) {
    C = static_cast<char>(std::toupper(static_cast<unsigned char>(C)));
  }
  return S;
}

// Input TopicHex as produced by the event decoder: 64 uppercase hex chars.
std::string topicUpper(std::uint64_t Value) {
  return toUpper(keyLower(Value));
}

std::string paddedHexTopic(const std::string &ShortHex) {
  std::string Padded(64 - ShortHex.size(), '0');
  return Padded + toUpper(ShortHex);
}

constexpr std::size_t kLargeLines = 4096;
constexpr std::uint64_t kLargeBase = 0x1A2B00ULL;

std::string buildCanonicalSortedLarge() {
  std::string Content;
  Content.reserve(kLargeLines * 88);
  for (std::size_t I = 0; I < kLargeLines; ++I) {
    const std::uint64_t Value = kLargeBase + 2 * I;
    const std::string Key = keyLower(Value);
    if (I == 0) {
      Content += "0x" + Key + "\tFirstEvent()\n";
    } else if (I == kLargeLines / 2) {
      Content += "0x" + Key + "\tMiddleEvent(uint256)\n";
      Content += "0x" + Key + "\tMiddleLaterEvent()\n";
    } else if (I == kLargeLines / 2 + 10) {
      Content += "0x" + Key + "\tCrLfEvent()   \r\n";
    } else if (I == kLargeLines - 1) {
      Content += "0x" + Key + "\tLastEvent()\n";
    } else {
      Content += "0x" + Key + "\tEvent" + std::to_string(I) + "()\n";
    }
  }
  return Content;
}

std::string buildSortedContentOfSize(std::size_t TargetSize,
                                     std::uint64_t &LastValue) {
  std::string Content;
  Content.reserve(TargetSize);
  LastValue = 0;
  for (std::uint64_t Value = 0x300000ULL;; ++Value) {
    const std::string Line = "0x" + keyLower(Value) + "\tEvent" +
                             std::to_string(Value) + "()\n";
    if (Content.size() + Line.size() > TargetSize) {
      break;
    }
    Content += Line;
    LastValue = Value;
  }
  if (Content.empty()) {
    return Content;
  }
  const std::size_t Remaining = TargetSize - Content.size();
  if (Remaining > 0) {
    Content.pop_back();
    Content.append(Remaining, ' ');
    Content.push_back('\n');
  }
  return Content;
}

std::string buildRuntimeAnomalyLarge() {
  std::string Content;
  Content.reserve(kLargeLines * 88);
  for (std::size_t I = 0; I < kLargeLines; ++I) {
    const std::uint64_t Value = kLargeBase + 2 * I;
    const std::string Key = keyLower(Value);
    if (I == 1) {
      // Line 1 is far from all 128 uniform probe offsets, so the canonical
      // probe accepts the file, but binary search for this key reaches it.
      Content += "0x" + toUpper(Key) + "\tRuntimeFallbackEvent()\r\n";
    } else if (I == kLargeLines - 1) {
      Content += "0x" + Key + "\tAfterFallbackLastEvent()\n";
    } else {
      Content += "0x" + Key + "\tHidden" + std::to_string(I) + "()\n";
    }
  }
  return Content;
}

void testTopicHexNormalizationParity() {
  TempDir Dir("normalize-parity");
  const std::string SmallPath = Dir.File("Small.facts");
  const std::string LargePath = Dir.File("Large.facts");
  const std::string KeyLowerStr = keyLower(kLargeBase);
  const std::string KeyUpperStr = toUpper(KeyLowerStr);
  std::string KeyMixedStr = KeyLowerStr;
  for (std::size_t I = 0; I < KeyMixedStr.size(); I += 2) {
    KeyMixedStr[I] = static_cast<char>(
        std::toupper(static_cast<unsigned char>(KeyMixedStr[I])));
  }

  writeFile(SmallPath, "0x" + KeyLowerStr + "\tFirstEvent()\n");
  writeFile(LargePath, buildCanonicalSortedLarge());

  struct Case {
    const char *Name;
    std::string Input;
    std::optional<std::string> Expected;
  };
  const std::vector<Case> Cases = {
      {"64 upper", KeyUpperStr, std::string("FirstEvent()")},
      {"64 lower", KeyLowerStr, std::string("FirstEvent()")},
      {"64 mixed", KeyMixedStr, std::string("FirstEvent()")},
      {"short lower", "1a2b00", std::string("FirstEvent()")},
      {"short mixed", "1A2b00", std::string("FirstEvent()")},
      {"0x short", "0x1a2b00", std::string("FirstEvent()")},
      {"0X short upper", "0X1A2B00", std::string("FirstEvent()")},
      {"0x 64 lower", "0x" + KeyLowerStr, std::string("FirstEvent()")},
      {"0X 64 mixed", "0X" + KeyMixedStr, std::string("FirstEvent()")},
      {"0X 64 upper", "0X" + KeyUpperStr, std::string("FirstEvent()")},
      {"empty", "", std::nullopt},
      {"prefix 0x only", "0x", std::nullopt},
      {"prefix 0X only", "0X", std::nullopt},
      {"whitespace only", "   ", std::nullopt},
      {"65 hex", KeyLowerStr + "0", std::nullopt},
      {"0x + 65 hex", "0x" + KeyLowerStr + "0", std::nullopt},
      {"invalid char g", std::string(63, '0') + "g", std::nullopt},
      {"0x invalid char G", "0xGG", std::nullopt},
      {"double prefix", "0x0x" + KeyLowerStr, std::nullopt},
  };

  for (const Case &C : Cases) {
    const std::string Prefix = std::string(C.Name);
    const std::optional<std::string> SmallResult =
        lookupExternalEventSignatureValue({SmallPath}, C.Input);
    const std::optional<std::string> LargeResult =
        lookupExternalEventSignatureValue({LargePath}, C.Input);
    checkBool(Prefix + " small/large parity", SmallResult == LargeResult);
    if (C.Expected.has_value()) {
      checkString(Prefix + " small", SmallResult, *C.Expected);
      checkString(Prefix + " large", LargeResult, *C.Expected);
    } else {
      checkNone(Prefix + " small", SmallResult);
      checkNone(Prefix + " large", LargeResult);
    }
  }
}

void testZeroByteAndEmptyFile() {
  TempDir Dir("zero-byte");
  const std::string EmptyPath = Dir.File("Empty.facts");
  const std::string GoodPath = Dir.File("Good.facts");
  writeFile(EmptyPath, "");
  writeFile(GoodPath, "0x1\tShortEvent()\n");

  checkNone("zero-byte file returns none",
            lookupExternalEventSignatureValue({EmptyPath},
                                              paddedHexTopic("1")));
  checkString("zero-byte file falls through to next file",
              lookupExternalEventSignatureValue({EmptyPath, GoodPath},
                                                paddedHexTopic("1")),
              "ShortEvent()");
}

void testLargeSortedBinarySearch() {
  TempDir Dir("large-sorted");
  const std::string Path = Dir.File("Large.facts");
  const std::string Content = buildCanonicalSortedLarge();
  checkBool("large sorted fixture exceeds 256 KiB",
            Content.size() > 256 * 1024);
  writeFile(Path, Content);

  const std::vector<std::string> Paths = {Path};
  checkString("large sorted first line",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase)),
              "FirstEvent()");
  checkString("large sorted middle line (duplicate first wins)",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2 * (kLargeLines / 2))),
              "MiddleEvent(uint256)");
  checkString("large sorted last line",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2 * (kLargeLines - 1))),
              "LastEvent()");
  checkString("large sorted CRLF/trailing-space trim",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2 * (kLargeLines / 2 + 10))),
              "CrLfEvent()");
  checkString("large sorted short mixed-case topic",
              lookupExternalEventSignatureValue(Paths, "1a2B00"),
              "FirstEvent()");

  checkNone("large sorted below first line",
            lookupExternalEventSignatureValue(Paths, std::string(64, '0')));
  checkNone("large sorted missing middle key",
            lookupExternalEventSignatureValue(
                Paths,
                topicUpper(kLargeBase + 2 * (kLargeLines / 2) + 1)));
  checkNone("large sorted above last line",
            lookupExternalEventSignatureValue(Paths, std::string(64, 'F')));
}

void testLargeNoTrailingNewline() {
  TempDir Dir("large-no-newline");
  const std::string Path = Dir.File("NoTrailingNewline.facts");
  std::string Content = buildCanonicalSortedLarge();
  checkBool("large no-newline fixture ends with newline",
            !Content.empty() && Content.back() == '\n');
  if (!Content.empty() && Content.back() == '\n') {
    Content.pop_back();
  }
  checkBool("large no-newline fixture exceeds 256 KiB",
            Content.size() > 256 * 1024);
  writeFile(Path, Content);

  const std::vector<std::string> Paths = {Path};
  checkString("large no-newline first line",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase)),
              "FirstEvent()");
  checkString("large no-newline middle line",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2 * (kLargeLines / 2))),
              "MiddleEvent(uint256)");
  checkString("large no-newline last line",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2 * (kLargeLines - 1))),
              "LastEvent()");
  checkNone("large no-newline missing key",
            lookupExternalEventSignatureValue(
                Paths,
                topicUpper(kLargeBase + 2 * (kLargeLines / 2) + 1)));
}

void testLargeTrailingBlankLine() {
  TempDir Dir("large-trailing-blank");
  const std::string Path = Dir.File("TrailingBlank.facts");
  std::string Content = buildCanonicalSortedLarge();
  Content.push_back('\n');
  checkBool("large trailing-blank fixture exceeds 256 KiB",
            Content.size() > 256 * 1024);
  writeFile(Path, Content);

  const std::vector<std::string> Paths = {Path};
  checkString("large trailing-blank first line",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase)),
              "FirstEvent()");
  checkString("large trailing-blank middle line",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2 * (kLargeLines / 2))),
              "MiddleEvent(uint256)");
  checkString("large trailing-blank last line",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2 * (kLargeLines - 1))),
              "LastEvent()");
  checkNone("large trailing-blank missing key",
            lookupExternalEventSignatureValue(Paths, std::string(64, '0')));
}

void testLargeDuplicateBoundaryKeys() {
  TempDir Dir("large-boundary-dups");
  const std::string Path = Dir.File("BoundaryDuplicates.facts");
  const std::uint64_t Base = kLargeBase + 0x100;
  std::string Content;
  Content.reserve(kLargeLines * 90);
  for (std::size_t I = 0; I < kLargeLines; ++I) {
    const std::uint64_t Value = Base + 2 * I;
    const std::string Key = keyLower(Value);
    if (I == 0) {
      Content += "0x" + Key + "\tFirstDupA()\n";
      Content += "0x" + Key + "\tFirstDupB()\n";
    } else if (I == kLargeLines - 1) {
      Content += "0x" + Key + "\tLastDupA()\n";
      Content += "0x" + Key + "\tLastDupB()\n";
    } else {
      Content += "0x" + Key + "\tBoundary" + std::to_string(I) + "()\n";
    }
  }
  checkBool("large boundary-duplicates fixture exceeds 256 KiB",
            Content.size() > 256 * 1024);
  writeFile(Path, Content);

  const std::vector<std::string> Paths = {Path};
  checkString("large first-line duplicate first wins",
              lookupExternalEventSignatureValue(Paths, topicUpper(Base)),
              "FirstDupA()");
  checkString("large last-line duplicate first wins",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(Base + 2 * (kLargeLines - 1))),
              "LastDupA()");
  checkString("large boundary middle line",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(Base + 2 * (kLargeLines / 2))),
              "Boundary2048()");
  checkNone("large boundary missing key",
            lookupExternalEventSignatureValue(
                Paths, topicUpper(Base + 2 * (kLargeLines / 2) + 1)));
}

void testThresholdBoundary() {
  TempDir Dir("threshold-boundary");
  constexpr std::size_t Threshold = 256 * 1024;
  const std::string ExactPath = Dir.File("Exact256KiB.facts");
  const std::string PlusOnePath = Dir.File("PlusOne256KiB.facts");
  std::uint64_t LastExact = 0;
  std::uint64_t LastPlusOne = 0;
  const std::string ExactContent =
      buildSortedContentOfSize(Threshold, LastExact);
  const std::string PlusOneContent =
      buildSortedContentOfSize(Threshold + 1, LastPlusOne);
  checkBool("exact 256 KiB fixture size",
            ExactContent.size() == Threshold);
  checkBool("256 KiB + 1 fixture size",
            PlusOneContent.size() == Threshold + 1);
  writeFile(ExactPath, ExactContent);
  writeFile(PlusOnePath, PlusOneContent);

  const auto CheckFile = [](const std::string &Name, const std::string &Path,
                            std::uint64_t LastValue) {
    const std::vector<std::string> Paths = {Path};
    const std::uint64_t FirstValue = 0x300000ULL;
    checkString(Name + " first key",
                lookupExternalEventSignatureValue(Paths,
                                                  topicUpper(FirstValue)),
                "Event" + std::to_string(FirstValue) + "()");
    checkString(Name + " middle key",
                lookupExternalEventSignatureValue(
                    Paths, topicUpper(FirstValue + 10)),
                "Event" + std::to_string(FirstValue + 10) + "()");
    checkString(Name + " last key",
                lookupExternalEventSignatureValue(Paths,
                                                  topicUpper(LastValue)),
                "Event" + std::to_string(LastValue) + "()");
    checkNone(Name + " missing key",
              lookupExternalEventSignatureValue(Paths,
                                                topicUpper(0x400000ULL)));
  };
  CheckFile("256 KiB boundary", ExactPath, LastExact);
  CheckFile("256 KiB+1 boundary", PlusOnePath, LastPlusOne);
}

void testLargeUnsortedFallback() {
  TempDir Dir("large-unsorted");
  const std::string Path = Dir.File("Unsorted.facts");
  std::string Content;
  Content.reserve(kLargeLines * 88);
  for (std::size_t I = kLargeLines; I > 0; --I) {
    const std::size_t Idx = I - 1;
    const std::uint64_t Value = kLargeBase + 2 * Idx;
    const std::string Key = keyLower(Value);
    if (Idx == kLargeLines / 2) {
      Content += "0x" + toUpper(Key) + "\tUpperMixedEvent()\r\n";
    } else if (Idx == 0) {
      Content += "0x" + Key + "\tUnsortedFirstValue()\n";
    } else {
      Content += "0x" + Key + "\tUnsorted" + std::to_string(Idx) + "()\n";
    }
  }
  checkBool("large unsorted fixture exceeds 256 KiB",
            Content.size() > 256 * 1024);
  writeFile(Path, Content);

  const std::vector<std::string> Paths = {Path};
  checkString("large unsorted middle canonical fallback",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2 * (kLargeLines / 2))),
              "UpperMixedEvent()");
  checkString("large unsorted high key value",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2 * (kLargeLines - 1))),
              "Unsorted4095()");
  checkString("large unsorted low key value",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase)),
              "UnsortedFirstValue()");
}

void testLargeRuntimeFallbackOnMidSearchAnomaly() {
  TempDir Dir("runtime-fallback");
  const std::string Path = Dir.File("HiddenAnomaly.facts");
  const std::string Content = buildRuntimeAnomalyLarge();
  checkBool("runtime anomaly fixture exceeds 256 KiB",
            Content.size() > 256 * 1024);
  writeFile(Path, Content);

  const std::vector<std::string> Paths = {Path};
  checkString("runtime need-fallback downgrade still hits",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2)),
              "RuntimeFallbackEvent()");
  checkString("downgraded map still hits later line",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2 * (kLargeLines - 1))),
              "AfterFallbackLastEvent()");
}

void testFallbackMissContinuesToSecondFile() {
  TempDir Dir("fallback-second-file");
  const std::string FirstPath = Dir.File("FirstAnomaly.facts");
  const std::string SecondPath = Dir.File("Second.facts");
  const std::string FirstContent = buildRuntimeAnomalyLarge();
  checkBool("fallback second fixture exceeds 256 KiB",
            FirstContent.size() > 256 * 1024);
  writeFile(FirstPath, FirstContent);
  const std::uint64_t SecondValue = 0x7F1234ULL;
  writeFile(SecondPath,
            "0x" + keyLower(SecondValue) + "\tSecondFileEvent()\n");

  const std::vector<std::string> Paths = {FirstPath, SecondPath};
  checkString("fallback anomaly key hits first file",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2)),
              "RuntimeFallbackEvent()");
  checkString("after downgrade miss in first falls through to second",
              lookupExternalEventSignatureValue(Paths,
                                                topicUpper(SecondValue)),
              "SecondFileEvent()");
  checkString("downgraded first file still hits later line",
              lookupExternalEventSignatureValue(
                  Paths, topicUpper(kLargeBase + 2 * 10)),
              "Hidden10()");
}

void testMultiFilePriorityAndSmallCompatibility() {
  TempDir Dir("multi-file");
  const std::string Missing = Dir.File("Missing.facts");
  const std::string ExtraLarge = Dir.File("EventSignatureExtra.facts");
  const std::string BaseSmall = Dir.File("EventSignature.facts");
  const std::string ExtraSmall = Dir.File("SmallExtra.facts");

  writeFile(ExtraLarge, buildCanonicalSortedLarge());
  const std::string SharedKey =
      keyLower(kLargeBase + 2 * (kLargeLines / 2));
  std::string BaseContent;
  BaseContent += "0x" + SharedKey + "\tBaseEvent()\n";
  BaseContent += "0x1\tShortEvent()\r\n";
  BaseContent += "0xAbCdEf\tMixedCaseEvent()\n";
  BaseContent += "0x2\tDupFirst()\n";
  BaseContent += "0x02\tDupSecond()\n";
  BaseContent += "0x3\tSmallTrim()   \r\n";
  writeFile(BaseSmall, BaseContent);

  std::string ExtraSmallContent;
  ExtraSmallContent += "0x" + SharedKey + "\tExtraSmallEvent()\n";
  writeFile(ExtraSmall, ExtraSmallContent);

  checkBool("small base fixture <= 256 KiB",
            BaseContent.size() <= 256 * 1024);

  const std::vector<std::string> PriorityPaths = {Missing, ExtraLarge,
                                                  BaseSmall};
  checkString("multi-file Extra > Base first wins",
              lookupExternalEventSignatureValue(
                  PriorityPaths, topicUpper(kLargeBase + 2 * (kLargeLines / 2))),
              "MiddleEvent(uint256)");
  checkString("multi-file falls through to small base",
              lookupExternalEventSignatureValue(PriorityPaths, paddedHexTopic("1")),
              "ShortEvent()");
  checkString("small base mixed-case file key",
              lookupExternalEventSignatureValue(
                  PriorityPaths, paddedHexTopic("AbCdEf")),
              "MixedCaseEvent()");
  checkString("small base duplicate normalized key first wins",
              lookupExternalEventSignatureValue(PriorityPaths, paddedHexTopic("2")),
              "DupFirst()");
  checkString("small base CRLF/trailing-space trim",
              lookupExternalEventSignatureValue(PriorityPaths, paddedHexTopic("3")),
              "SmallTrim()");

  const std::vector<std::string> SmallFirstPaths = {ExtraSmall, ExtraLarge,
                                                    BaseSmall};
  checkString("small first file still overrides later large file",
              lookupExternalEventSignatureValue(
                  SmallFirstPaths, topicUpper(kLargeBase + 2 * (kLargeLines / 2))),
              "ExtraSmallEvent()");
}

void testCacheRefreshOnSamePathAndCreation() {
  TempDir Dir("cache-refresh");
  const std::string Path = Dir.File("Mutable.facts");
  const std::uint64_t KeyA = 0xABC001ULL;
  const std::uint64_t KeyB = 0xABC002ULL;
  writeFile(Path, "0x" + keyLower(KeyA) + "\tFirstValue()\n");
  checkString("cache initial value",
              lookupExternalEventSignatureValue({Path}, topicUpper(KeyA)),
              "FirstValue()");

  // Same-size content update on the same path relies on mtime/stat refresh.
  writeFile(Path, "0x" + keyLower(KeyB) + "\tUpdatedVal()\n");
  bumpMtime(Path);
  checkNone("cache same-size update old key gone",
            lookupExternalEventSignatureValue({Path}, topicUpper(KeyA)));
  checkString("cache same-size update new key present",
              lookupExternalEventSignatureValue({Path}, topicUpper(KeyB)),
              "UpdatedVal()");

  writeFile(Path, "0x" + keyLower(KeyB) + "\tUpdatedAgainValue()\n");
  bumpMtime(Path);
  checkString("cache same-path value update refreshed",
              lookupExternalEventSignatureValue({Path}, topicUpper(KeyB)),
              "UpdatedAgainValue()");

  const std::string ModePath = Dir.File("ModeSwitch.facts");
  writeFile(ModePath, buildCanonicalSortedLarge());
  checkString("cache large sorted initial",
              lookupExternalEventSignatureValue({ModePath},
                                                topicUpper(kLargeBase)),
              "FirstEvent()");
  writeFile(ModePath,
            "0x" + keyLower(kLargeBase) + "\tSmallAfterLarge()\n");
  bumpMtime(ModePath);
  checkString("cache same path large-to-small refresh",
              lookupExternalEventSignatureValue({ModePath},
                                                topicUpper(kLargeBase)),
              "SmallAfterLarge()");

  const std::string CreatedPath = Dir.File("CreatedLater.facts");
  checkNone("cache missing file before creation",
            lookupExternalEventSignatureValue({CreatedPath},
                                              topicUpper(KeyA)));
  writeFile(CreatedPath,
            "0x" + keyLower(KeyA) + "\tCreatedLaterEvent()\n");
  checkString("cache missing file refreshed after creation",
              lookupExternalEventSignatureValue({CreatedPath},
                                                topicUpper(KeyA)),
              "CreatedLaterEvent()");
}

} // namespace

int main() {
  testTopicHexNormalizationParity();
  testZeroByteAndEmptyFile();
  testLargeSortedBinarySearch();
  testLargeNoTrailingNewline();
  testLargeTrailingBlankLine();
  testLargeDuplicateBoundaryKeys();
  testThresholdBoundary();
  testLargeUnsortedFallback();
  testLargeRuntimeFallbackOnMidSearchAnomaly();
  testFallbackMissContinuesToSecondFile();
  testMultiFilePriorityAndSmallCompatibility();
  testCacheRefreshOnSamePathAndCreation();

  if (Failures != 0) {
    llvm::errs() << Failures << " failed, " << Passed << " passed\n";
    return 1;
  }
  llvm::outs() << Passed << " checks passed\n";
  return 0;
}
