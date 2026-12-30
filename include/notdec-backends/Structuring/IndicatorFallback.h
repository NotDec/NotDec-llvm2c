#ifndef NOTDEC_BACKENDS_STRUCTURING_INDICATORFALLBACK_H
#define NOTDEC_BACKENDS_STRUCTURING_INDICATORFALLBACK_H

#include "notdec-backends/Structuring/StructuredCFG.h"

#include <cstddef>
#include <cstdint>
#include <set>

namespace notdec::backend::structuring {

struct IndicatorFallbackStats {
  bool Changed = false;
  bool Failed = false;
  std::size_t RegionCount = 0;
  std::size_t StateCount = 0;
  std::size_t MaxRegionStates = 0;
  std::set<std::uint32_t> IndicatorVars;
};

IndicatorFallbackStats
runIndicatorFallback(const StructuredCFG &Cfg, StructuredTree &Tree);

} // namespace notdec::backend::structuring

#endif
