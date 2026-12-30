#include "BodyBuilderInternal.h"

#include <cstring>

#include <llvm/Support/FileSystem.h>
#include <llvm/Support/MemoryBuffer.h>

namespace notdec::backend::solidity::detail {




namespace {

std::string trimAsciiWhitespace(llvm::StringRef Text) {
  std::size_t Begin = 0;
  while (Begin < Text.size() &&
         std::isspace(static_cast<unsigned char>(Text[Begin]))) {
    ++Begin;
  }
  std::size_t End = Text.size();
  while (End > Begin &&
         std::isspace(static_cast<unsigned char>(Text[End - 1]))) {
    --End;
  }
  return Text.slice(Begin, End).str();
}

} // namespace

std::vector<std::string> resolveEventSignaturesPaths() {
  if (const char *EnvPath = std::getenv("NOTDEC_EVENT_SIGNATURES");
      EnvPath != nullptr) {
    std::string Trimmed = trimAsciiWhitespace(EnvPath);
    if (!Trimmed.empty()) {
      std::string Lower;
      Lower.reserve(Trimmed.size());
      for (unsigned char C : Trimmed) {
        Lower.push_back(static_cast<char>(std::tolower(C)));
      }
      if (Lower == "0" || Lower == "off" || Lower == "false" ||
          Lower == "none") {
        return {};
      }
      std::vector<std::string> Paths;
      std::size_t Begin = 0;
      while (Begin <= Trimmed.size()) {
        std::size_t Colon = Trimmed.find(':', Begin);
        llvm::StringRef Part =
            Colon == std::string::npos
                ? llvm::StringRef(Trimmed).drop_front(Begin)
                : llvm::StringRef(Trimmed).slice(Begin, Colon);
        std::string Path = trimAsciiWhitespace(Part);
        if (!Path.empty()) {
          Paths.push_back(std::move(Path));
        }
        if (Colon == std::string::npos) {
          break;
        }
        Begin = Colon + 1;
      }
      return Paths;
    }
  }
  std::string ExePath = llvm::sys::fs::getMainExecutable(
      nullptr, reinterpret_cast<void *>(&resolveEventSignaturesPaths));
  if (ExePath.empty()) {
    return {};
  }
  llvm::StringRef ExeDir = llvm::sys::path::parent_path(ExePath);
  std::vector<std::string> Paths;
  auto AddIfFile = [&](const llvm::SmallString<256> &Candidate) {
    if (!llvm::sys::fs::is_regular_file(Candidate)) {
      return;
    }
    std::string Path = Candidate.str().str();
    if (std::find(Paths.begin(), Paths.end(), Path) == Paths.end()) {
      Paths.push_back(std::move(Path));
    }
  };
  // Extra files always take precedence over base files, regardless of
  // whether they live next to the executable or in share/notdec.
  for (const char *Name :
       {"EventSignatureExtra.facts", "EventSignature.facts"}) {
    llvm::SmallString<256> ExeCandidate(ExeDir);
    llvm::sys::path::append(ExeCandidate, Name);
    AddIfFile(ExeCandidate);
    llvm::SmallString<256> ShareCandidate(ExeDir);
    llvm::sys::path::append(ShareCandidate, "..", "share", "notdec", Name);
    AddIfFile(ShareCandidate);
  }
  return Paths;
}

bool isFixedScalarAbiType(llvm::StringRef T) {
  if (T == "address" || T == "bool") {
    return true;
  }
  if (T.starts_with("uint") || T.starts_with("int")) {
    llvm::StringRef Suffix =
        T.starts_with("uint") ? T.drop_front(4) : T.drop_front(3);
    unsigned Bits = 0;
    return !Suffix.empty() && !Suffix.getAsInteger(10, Bits) &&
           Bits >= 8 && Bits <= 256 && Bits % 8 == 0;
  }
  if (T.starts_with("bytes")) {
    llvm::StringRef Suffix = T.drop_front(5);
    unsigned N = 0;
    return !Suffix.empty() && !Suffix.getAsInteger(10, N) &&
           N >= 1 && N <= 32;
  }
  return false;
}

bool isDynamicAbiType(llvm::StringRef T) {
  return T == "string" || T == "bytes" || T.ends_with("[]");
}

bool isSupportedDynamicEventAbiType(llvm::StringRef T) {
  if (T == "string" || T == "bytes") {
    return true;
  }
  if (!T.ends_with("[]")) {
    return false;
  }
  llvm::StringRef Elem = T.drop_back(2);
  if (Elem.empty() || Elem.contains("[") || Elem.contains("]")) {
    return false;
  }
  return isFixedScalarAbiType(Elem);
}

bool knownEventHasDynamicData(const BodyBuilder::KnownEventSpec &Spec) {
  for (const BodyBuilder::KnownEventParam &Param : Spec.Params) {
    if (!Param.Indexed && isDynamicAbiType(Param.Type)) {
      return true;
    }
  }
  return false;
}

bool eventTypeNeedsMemoryLocation(llvm::StringRef Type) {
  return isDynamicAbiType(Type);
}

std::optional<BodyBuilder::KnownEventSpec> lookupKnownEventTable(
    const std::string &TopicHex, unsigned IndexedCount,
    std::optional<unsigned> ConstDataWords) {
  struct Entry {
    const char *TopicHex;
    unsigned IndexedCount;
    unsigned DataWords;
    const char *Name;
    std::initializer_list<KnownEventParam> Params;
  };
  static const Entry kKnownEvents[] = {
      {"DDF252AD1BE2C89B69C2B068FC378DAA952BA7F163C4A11628F55A4DF523B3EF", 2, 1,
       "Transfer",
       {{"address", "from", true}, {"address", "to", true}, {"uint256", "value", false}}},
      {"DDF252AD1BE2C89B69C2B068FC378DAA952BA7F163C4A11628F55A4DF523B3EF", 3, 0,
       "Transfer",
       {{"address", "from", true}, {"address", "to", true}, {"uint256", "tokenId", true}}},
      {"8C5BE1E5EBEC7D5BD14F71427D1E84F3DD0314C0F7B2291E5B200AC8C7C3B925", 2, 1,
       "Approval",
       {{"address", "owner", true}, {"address", "spender", true}, {"uint256", "value", false}}},
      {"8C5BE1E5EBEC7D5BD14F71427D1E84F3DD0314C0F7B2291E5B200AC8C7C3B925", 3, 0,
       "Approval",
       {{"address", "owner", true}, {"address", "approved", true}, {"uint256", "tokenId", true}}},
      {"17307EAB39AB6107E8899845AD3D59BD9653F200F220920489CA2B5937696C31", 2, 1,
       "ApprovalForAll",
       {{"address", "owner", true}, {"address", "operator", true}, {"bool", "approved", false}}},
      {"8BE0079C531659141344CD1FD0A4F28419497F9722A3DAAFE3B4186F6B6457E0", 2, 0,
       "OwnershipTransferred",
       {{"address", "previousOwner", true}, {"address", "newOwner", true}}},
      {"38D16B8CAC22D99FC7C124B9CD0DE2D3FA1FAEF420BFE791D8C362D765E22700", 2, 0,
       "OwnershipTransferStarted",
       {{"address", "previousOwner", true}, {"address", "newOwner", true}}},
      {"C7F505B2F371AE2175EE4913F4499E1F2633A7B5936321EED1CDAEB6115181D2", 0, 1,
       "Initialized",
       {{"uint64", "version", false}}},
      {"7F26B83FF96E1F2B6A682F133852F6798A09C465DA95921460CEFB3847402498", 0, 1,
       "Initialized",
       {{"uint8", "version", false}}},
      {"BC7CD75A20EE27FD9ADEBAB32041F755214DBC6BFFA90CC0225B39DA2E5C2D3B", 1, 0,
       "Upgraded",
       {{"address", "implementation", true}}},
      {"1CF3B03A6CF19FA2BABA4DF148E9DCABEDEA7F8A5C07840E207E5C089BE95D3E", 1, 0,
       "BeaconUpgraded",
       {{"address", "beacon", true}}},
      {"7E644D79422F17C01E4894B5F4F588D331EBFA28653D42AE832DC59E38C9798F", 0, 2,
       "AdminChanged",
       {{"address", "previousAdmin", false}, {"address", "newAdmin", false}}},
      {"62E78CEA01BEE320CD4E420270B5EA74000D11B0C9F74754EBDBFC544B05A258", 0, 1,
       "Paused",
       {{"address", "account", false}}},
      {"5DB9EE0A495BF2E6FF9C91A7834C1BA4FDD244A5E8AA4E537BD38AEAE4B073AA", 0, 1,
       "Unpaused",
       {{"address", "account", false}}},
      {"2F8788117E7EFF1D82E926EC794901D17C78024A50270940304540A733656F0D", 3, 0,
       "RoleGranted",
       {{"bytes32", "role", true}, {"address", "account", true}, {"address", "sender", true}}},
      {"F6391F5C32D9C69D2A47EA670B442974B53935D1EDC7FD64EB21E047A839171B", 3, 0,
       "RoleRevoked",
       {{"bytes32", "role", true}, {"address", "account", true}, {"address", "sender", true}}},
      {"BD79B86FFE0AB8E8776151514217CD7CACD52C909F66475C3AF44E129F0B00FF", 3, 0,
       "RoleAdminChanged",
       {{"bytes32", "role", true}, {"bytes32", "previousAdminRole", true}, {"bytes32", "newAdminRole", true}}},
      {"C3D58168C5AE7397731D063D5BBF3D657854427343F4C083240F7AACAA2D0F62", 3, 2,
       "TransferSingle",
       {{"address", "operator", true}, {"address", "from", true}, {"address", "to", true}, {"uint256", "id", false}, {"uint256", "value", false}}},
      {"4A39DC06D4C0DBC64B70AF90FD698A233A518AA5D07E595D983B8C0526C8F7FB", 3, 0,
       "TransferBatch",
       {{"address", "operator", true}, {"address", "from", true}, {"address", "to", true}, {"uint256[]", "ids", false}, {"uint256[]", "values", false}}},
      {"6BB7FF708619BA0610CBA295A58592E0451DEE2622938C8755667688DAF3529B", 1, 0,
       "URI",
       {{"string", "value", false}, {"uint256", "id", true}}},
      {"9D8F7706EA1113D1A167B526ECA956215946DD36CC7DF39EB16180222D8B5DF7", 1, 1,
       "ExcludeFromFees",
       {{"address", "account", true}, {"bool", "isExcluded", false}}},
      {"17BBFB9A6069321B6DED73BD96327C9E6B7212A5CD51FF219CD61370ACAFB561", 0, 3,
       "SwapAndLiquify",
       {{"uint256", "tokensSwapped", false}, {"uint256", "ethReceived", false}, {"uint256", "tokensIntoLiqudity", false}}},
      {"E1FFFCC4923D04B559F4D29A8BFC6CDA04EB5B0D3C460751C2402C5C5CC9109C", 1, 1,
       "Deposit",
       {{"address", "dst", true}, {"uint256", "wad", false}}},
      {"7FCF532C15F0A6DB0BD6D0E038BEA71D30D808C7D98CB3BF7268A95BF5081B65", 1, 1,
       "Withdrawal",
       {{"address", "src", true}, {"uint256", "wad", false}}},
      {"FFA9187BF1F18BF477BD0EA1BCBB64E93B6A98132473929EDFCE215CD9B16FAB", 2, 0,
       "SetAutomatedMarketMakerPair",
       {{"address", "pair", true}, {"bool", "value", true}}},
      {"53726DFCAF90650AA7EB35524F4D3220F07413C8D6CB404CC8C18BF5591BC159", 0, 1,
       "SwapAndLiquifyEnabledUpdated",
       {{"bool", "enabled", false}}},
      {"D78AD95FA46C994B6551D0DA85FC275FE613CE37657FB8D5E3D130840159D822", 2, 4,
       "Swap",
       {{"address", "sender", true}, {"uint256", "amount0In", false}, {"uint256", "amount1In", false}, {"uint256", "amount0Out", false}, {"uint256", "amount1Out", false}, {"address", "to", true}}},
      {"1C411E9A96E071241C2F21F7726B17AE89E3CAB4C78BE50E062B03A9FFFBBAD1", 0, 2,
       "Sync",
       {{"uint112", "reserve0", false}, {"uint112", "reserve1", false}}},
      {"4C209B5FC8AD50758F13E2E1088BA56A560DFF690A1C6FEF26394F4C03821C4F", 1, 2,
       "Mint",
       {{"address", "sender", true}, {"uint256", "amount0", false}, {"uint256", "amount1", false}}},
      {"DCCD412F0B1252819CB1FD330B93224CA42612892BB3F4F789976E6D81936496", 2, 2,
       "Burn",
       {{"address", "sender", true}, {"uint256", "amount0", false}, {"uint256", "amount1", false}, {"address", "to", true}}},
      {"0D3648BD0F6BA80134A33BA9275AC585D9D315F0AD8355CDDEFDE31AFA28D0E9", 2, 2,
       "PairCreated",
       {{"address", "token0", true}, {"address", "token1", true}, {"address", "pair", false}, {"uint256", "index", false}}},
      {"3134E8A2E6D97E929A7E54011EA5485D7D196DD5F0BA4D4EF95803E8E3FC257F", 3, 0,
       "DelegateChanged",
       {{"address", "delegator", true}, {"address", "fromDelegate", true}, {"address", "toDelegate", true}}},
      {"DEC2BACDD2F05B59DE34DA9B523DFF8BE42E5E38E818C82FDB0BAE774387A724", 1, 2,
       "DelegateVotesChanged",
       {{"address", "delegate", true}, {"uint256", "previousBalance", false}, {"uint256", "newBalance", false}}},
      {"F39E6E1EB0EDCF53C221607B54B00CD28F3196FED0A24994DC308B8F611B682D", 1, 0,
       "OwnerAddition",
       {{"address", "owner", true}}},
      {"8001553A916EF2F495D26A907CC54D96ED840D7BDA71E73194BF5A9DF7A76B90", 1, 0,
       "OwnerRemoval",
       {{"address", "owner", true}}},
      {"4A504A94899432A9846E1AA406DCEB1BCFD538BB839071D49D1E5E23F5BE30EF", 2, 0,
       "Confirmation",
       {{"address", "sender", true}, {"uint256", "transactionId", true}}},
      {"F6A317157440607F36269043EB55F1287A5A19BA2216AFEAB88CD46CBCFB88E9", 2, 0,
       "Revocation",
       {{"address", "sender", true}, {"uint256", "transactionId", true}}},
      {"C0BA8FE4B176C1714197D43B9CC6BCF797A4A7461C5FE8D0EF6E184AE7601E51", 1, 0,
       "Submission",
       {{"uint256", "transactionId", true}}},
      {"33E13ECB54C3076D8E8BB8C2881800A4D972B792045FFAE98FDF46DF365FED75", 1, 0,
       "Execution",
       {{"uint256", "transactionId", true}}},
      {"526441BB6C1ABA3C9A4A6CA1D6545DA9C2333C8C48343EF398EB858D72B79236", 1, 0,
       "ExecutionFailure",
       {{"uint256", "transactionId", true}}},
      {"A3F1EE9126A074D9326C682F561767F710E927FAA811F7A99829D49DC421797A", 0, 1,
       "RequirementChange",
       {{"uint256", "required", false}}},
      {"95BA64C95D85E67AC83A0476C4A62AC2CF8AB2D0407545B8C9D79C3EEFA62829", 3, 0,
       "LogForbid",
       {{"bytes32", "src", true}, {"bytes32", "dst", true}, {"bytes32", "sig", true}}},
      {"6F50375045128971C5469D343039BA7B8E30A5B190453737B28BDA6F7A306771", 3, 0,
       "LogPermit",
       {{"bytes32", "src", true}, {"bytes32", "dst", true}, {"bytes32", "sig", true}}},
      {"04DBA622D284ED0014EE4B9A6A68386BE1A4C08A4913AE272DE89199CC686163", 0, 1,
       "OwnershipTransferred",
       {{"address", "newOwner", false}}},
      {"DCBC1C05240F31FF3AD067EF1EE35CE4997762752E3A095284754544F4C709D7", 2, 2,
       "Deposit",
       {{"address", "sender", true}, {"address", "owner", true}, {"uint256", "assets", false}, {"uint256", "shares", false}}},
      {"FBDE797D201C681B91056529119E0B02407C7BB96A4A2C75C01FC9667232C8DB", 3, 2,
       "Withdraw",
       {{"address", "sender", true}, {"address", "receiver", true}, {"address", "owner", true}, {"uint256", "assets", false}, {"uint256", "shares", false}}},
      {"F8E1A15ABA9398E019F0B49DF1A4FDE98EE17AE345CB5F6B5E2C27F5033E8CE7", 0, 1,
       "MetadataUpdate",
       {{"uint256", "_tokenId", false}}},
      {"6BD5C950A8D8DF17F772F5AF37CB3655737899CBF903264B9795592DA439661C", 0, 2,
       "BatchMetadataUpdate",
       {{"uint256", "_fromTokenId", false}, {"uint256", "_toTokenId", false}}},
      {"9CDCF2F7714CCA3508C7F0110B04A90A80A3A8DD0E35DE99689DB74D28C5383E", 0, 4,
       "Claimed",
       {{"address", "account", false}, {"uint256", "amount0", false}, {"uint256", "amount1", false}, {"uint256", "amount2", false}}},
      {"454C91AE84FCC766DDDA0DCB289F26B3D0176EFEACF4061FC219FA6CA8C3048D", 0, 0,
       "AutoNukeLP",
       {}},
      {"49926BBEBE8474393F434DFA4F78694C0923EFA07D19F2284518BFABD06EB737", 1, 4,
       "Swap",
       {{"address", "sender", true}, {"uint256", "amount0In", false}, {"uint256", "amount1In", false}, {"uint256", "amount0Out", false}, {"uint256", "amount1Out", false}}},
      {"8462566617872A3FBAB94534675218431FF9E204063EE3F4F43D965626A39ABB", 0, 0,
       "ManualNukeLP",
       {}},
      {"EBEDB8B3C678666E7F36970BC8F57ABF6D8FA2E828C0DA91EA5B75BF68ED101A", 1, 1,
       "Stake",
       {{"address", "user", true}, {"uint256", "amount", false}}},
      {"9A5A8A32AFD899E7F95003C6E21C9FAB2D50E11992439D14472229180C60C7AA", 0, 1,
       "RemoveLiquidity",
       {{"uint256", "amount", false}}},
      {"F7EDD1A72D399EB95C56C07C5A26F00A9096735269C96C75CAA8FC4E15BCD5D2", 0, 1,
       "SwapAndLiquifyAmountUpdated",
       {{"uint256", "amount", false}}},
      {"5A272403B402D892977DF56625F4164CCAF70CA3863991C43ECFE76A6905B0A1", 0, 1,
       "SetAdmin",
       {{"address", "admin", false}}},
      {"55678E47D0A699D3AB99B0184C4FF14F2246BA80522DEB921AA0C8823578C44A", 0, 1,
       "CaughtEarlyBuyer",
       {{"address", "sniper", false}}},
      {"D7F28048575EEAD8851D024EAD087913957DFB4FD1A02B4D1573F5352A5A2BE3", 0, 3,
       "LiquidityAdded",
       {{"uint256", "amount0", false}, {"uint256", "amount1", false}, {"uint256", "liquidity", false}}},
      {"2F658B440C35314F52658EA8A740E05B284CDC84DC9AE01E891F21B8933E7CAD", 0, 1,
       "AuthorityUpdated",
       {{"address", "authority", false}}},
      {"A751787977EEB3902E30E1D19CA00C6AD274A1F622C31A206E32366700B05674", 2, 0,
       "marketingWalletUpdated",
       {{"address", "newWallet", true}, {"address", "oldWallet", true}}},
      {"C052130BC4EF84580DB505783484B067EA8B71B3BCA78A7E12DB7AEA8658F004", 3, 2,
       "RewardsClaimed",
       {{"address", "user", true}, {"address", "reward", true}, {"address", "to", true}, {"address", "claimer", false}, {"uint256", "amount", false}}},
      {"90B8024C4923D3873FF5B9FCB43D0360D4B9217FA41225D07BA379993552E743", 2, 0,
       "devWalletUpdated",
       {{"address", "newWallet", true}, {"address", "oldWallet", true}}},
      {"AC1777479F07F3E7C34DA8402139D54027A6A260CAAAE168BDEE825CA5580DC5", 2, 5,
       "AssetConfigUpdated",
       {{"address", "asset", true}, {"address", "reward", true}, {"uint256", "oldEmission", false}, {"uint256", "newEmission", false}, {"uint256", "oldDistributionEnd", false}, {"uint256", "newDistributionEnd", false}, {"uint256", "assetIndex", false}}},
      {"FAF1B77ED79F6E898C44DD8AB36B330C7B2FD39BCAAB05ED6362480DF8703965", 2, 0,
       "developmentWalletUpdated",
       {{"address", "newWallet", true}, {"address", "oldWallet", true}}},
      {"CA4F2F25D0898EDD99413412FB94012F9E54EC8142F9B093E7720646A95B16A9", 0, 2,
       "NewPendingAdmin",
       {{"address", "oldPendingAdmin", false}, {"address", "newPendingAdmin", false}}},
      {"E945CCEE5D701FC83F9B8AA8CA94EA4219EC1FCBD4F4CAB4F0EA57C5C3E1D815", 0, 2,
       "NewPendingImplementation",
       {{"address", "oldPendingImplementation", false}, {"address", "newPendingImplementation", false}}},
      {"1A1CD5483E52E60B9FF7F3B9D1DB3BBD9E9D21C6324AD3A8C79DBA9B75E62F4D", 2, 0,
       "RewardOracleUpdated",
       {{"address", "reward", true}, {"address", "rewardOracle", true}}},
      {"8CA1D928F1D72493A6B78C4F74AABDE976BC37FFE2570F2A1CE5A8ABD3DDE0AA", 2, 0,
       "TransferStrategyInstalled",
       {{"address", "reward", true}, {"address", "transferStrategy", true}}},
      {"390B1276974B9463E5D66AB10DF69B6F3D7B930EB066A0E66DF327EDD2CC811C", 2, 1,
       "Unstake",
       {{"address", "user", true}, {"address", "token", true}, {"uint256", "amount", false}}},
      {"FBBC329437E8C79F847E170730AD6DD04106B7511CAD70D06D635886D92DE83C", 2, 0,
       "devAddressUpdated",
       {{"address", "newWallet", true}, {"address", "oldWallet", true}}},
      {"A64373A629BC0C09EACF8A9CC2C7B070FA0A8B7E2E9B8AAEE408A3C02EB1676B", 2, 0,
       "marketingAddressUpdated",
       {{"address", "newWallet", true}, {"address", "oldWallet", true}}},
      {"47C33AA230EB5FD181505AA7BEFEADDD9B8A6F983989CEA73A7868448C3A9ED9", 2, 1,
       "tokensRescued",
       {{"address", "token", true}, {"address", "to", true}, {"uint256", "amount", false}}},
      {"45B96FE442630264581B197E84BBADA861235052C5A1AADFFF9EA4E40A969AA0", 0, 3,
       "Failure",
       {{"uint256", "error", false}, {"uint256", "info", false}, {"uint256", "detail", false}}},
      {"947F344D56E1E8C70DC492FB94C4DDDDD490C016AAB685F5E7E47B2E85CB44CF", 0, 1,
       "MaxTxAmountUpdated",
       {{"uint256", "maxTxAmount", false}}},
      {"F9FFABCA9C8276E99321725BCB43FB076A6C66A54B7F21C4E8146D8519B417DC", 0, 2,
       "NewAdmin",
       {{"address", "oldAdmin", false}, {"address", "newAdmin", false}}},
      {"D604DE94D45953F9138079EC1B82D533CB2160C906D1076D1F7ED54BEFBCA97A", 0, 2,
       "NewImplementation",
       {{"address", "oldImplementation", false}, {"address", "newImplementation", false}}},
      {"891AFE029C75C4F8C5855FC3480598BC5A53739344F6AE575BDB7EA2A79F56B3", 3, 2,
       "WithdrawalFinalized",
       {{"address", "l1Token", false}, {"address", "from", true}, {"address", "to", true}, {"uint256", "exitNum", true}, {"uint256", "amount", false}}},
  };
  for (const Entry &E : kKnownEvents) {
    if (E.IndexedCount != IndexedCount || TopicHex != E.TopicHex) {
      continue;
    }
    bool Dynamic = false;
    unsigned NonIndexedParams = 0;
    unsigned DynamicNonIndexedParams = 0;
    for (const KnownEventParam &Param : E.Params) {
      if (!Param.Indexed && isDynamicAbiType(Param.Type)) {
        Dynamic = true;
      }
      if (!Param.Indexed) {
        ++NonIndexedParams;
        if (isDynamicAbiType(Param.Type)) {
          ++DynamicNonIndexedParams;
        }
      }
    }
    if (Dynamic && ConstDataWords.has_value() &&
        *ConstDataWords < NonIndexedParams + DynamicNonIndexedParams) {
      // Every non-indexed parameter owns at least one head word, and each
      // dynamic non-indexed parameter also owns a length word in the tail.
      // A shorter log is truncated and must not claim the full signature.
      continue;
    }
    if (!Dynamic && ConstDataWords.has_value() &&
        E.DataWords != *ConstDataWords) {
      continue;
    }
    return KnownEventSpec{
        E.Name, std::vector<KnownEventParam>(E.Params.begin(), E.Params.end()),
        Dynamic ? 0u : E.DataWords};
  }
  return std::nullopt;
}

namespace {

constexpr std::size_t kExternalFactsSmallFileThreshold = 256 * 1024;
constexpr std::size_t kNormalizedTopicHexSize = 64;
constexpr std::size_t kCanonicalSortedKeySize = 66; // "0x" + 64 lower hex
constexpr std::size_t kSortedProbeSamples = 128;
constexpr std::size_t kMaxProbeLineBytes = 4096;

// Normalize an event topic into the canonical 64-character uppercase hex key
// used by both the small-file Map and large sorted-file paths.  An optional
// leading "0x"/"0X" is stripped; empty, overlong (>64 hex chars) or non-hex
// inputs are rejected by returning an empty string.
std::string normalizeTopicHex(llvm::StringRef TopicHex) {
  if (TopicHex.size() >= 2 && TopicHex[0] == '0' &&
      (TopicHex[1] == 'x' || TopicHex[1] == 'X')) {
    TopicHex = TopicHex.drop_front(2);
  }
  if (TopicHex.empty() || TopicHex.size() > kNormalizedTopicHexSize) {
    return {};
  }
  std::string Normalized(kNormalizedTopicHexSize - TopicHex.size(), '0');
  Normalized.reserve(kNormalizedTopicHexSize);
  for (char C : TopicHex) {
    if (C >= '0' && C <= '9') {
      Normalized.push_back(C);
    } else if (C >= 'a' && C <= 'f') {
      Normalized.push_back(static_cast<char>(C - 'a' + 'A'));
    } else if (C >= 'A' && C <= 'F') {
      Normalized.push_back(C);
    } else {
      return {};
    }
  }
  return Normalized;
}

bool isLowerHexDigit(char C) {
  return (C >= '0' && C <= '9') || (C >= 'a' && C <= 'f');
}

bool isCanonicalSortedLine(llvm::StringRef Line, llvm::StringRef &Key) {
  if (Line.size() < kCanonicalSortedKeySize + 1) {
    return false;
  }
  if (Line[0] != '0' || Line[1] != 'x') {
    return false;
  }
  for (std::size_t I = 2; I < kCanonicalSortedKeySize; ++I) {
    if (!isLowerHexDigit(Line[I])) {
      return false;
    }
  }
  if (Line[kCanonicalSortedKeySize] != '\t') {
    return false;
  }
  Key = Line.take_front(kCanonicalSortedKeySize);
  return true;
}

std::size_t findNewlineFrom(llvm::StringRef Data, std::size_t From) {
  if (From >= Data.size()) {
    return llvm::StringRef::npos;
  }
  const void *Found =
      std::memchr(Data.data() + From, '\n', Data.size() - From);
  if (Found == nullptr) {
    return llvm::StringRef::npos;
  }
  return static_cast<const char *>(Found) - Data.data();
}

std::size_t findNewlineBounded(llvm::StringRef Data, std::size_t From,
                               std::size_t Limit) {
  if (From >= Data.size() || Limit == 0) {
    return llvm::StringRef::npos;
  }
  const std::size_t Span = std::min(Limit, Data.size() - From);
  const void *Found = std::memchr(Data.data() + From, '\n', Span);
  if (Found == nullptr) {
    return llvm::StringRef::npos;
  }
  return static_cast<const char *>(Found) - Data.data();
}

std::size_t findLastNewlineBefore(llvm::StringRef Data, std::size_t End) {
  for (std::size_t I = End; I > 0; --I) {
    if (Data[I - 1] == '\n') {
      return I - 1;
    }
  }
  return llvm::StringRef::npos;
}

llvm::StringRef lineAt(llvm::StringRef Data, std::size_t Start,
                       std::size_t &LineEnd, std::size_t &Next) {
  std::size_t NL = findNewlineFrom(Data, Start);
  if (NL == llvm::StringRef::npos) {
    LineEnd = Data.size();
    Next = Data.size();
  } else {
    LineEnd = NL;
    Next = NL + 1;
  }
  return Data.slice(Start, LineEnd);
}

std::string extractSignatureValue(llvm::StringRef Line) {
  llvm::StringRef Value = Line.drop_front(kCanonicalSortedKeySize + 1);
  while (!Value.empty() && (Value.back() == '\r' || Value.back() == '\n' ||
                            Value.back() == ' ')) {
    Value = Value.drop_back();
  }
  return Value.str();
}

bool probeCanonicalSortedFile(llvm::StringRef Data) {
  if (Data.empty()) {
    return false;
  }
  // Large (>256 KiB) files are mmap-backed and use binary search only when
  // they satisfy the canonical sorted contract: every line is
  // "0x<64 lowercase hex>\t<signature>" in nondecreasing key order, with each
  // line bounded to <4 KiB.  The probe samples the first/last lines and 128
  // bounded offsets; any detected anomaly falls back to the full Map parser.
  // Sampling is only an optimization: at runtime binary search validates every
  // visited/neighbouring/scanned line and returns NeedFallback on any
  // canonical-form or ordering violation, atomically downgrading the file to
  // the full Map parser, so probe false negatives/positives never affect
  // lookup correctness.
  std::size_t FirstEnd = findNewlineBounded(Data, 0, kMaxProbeLineBytes);
  if (FirstEnd == llvm::StringRef::npos) {
    // Single-line file: accept only a bounded, canonical line.
    if (Data.size() >= kMaxProbeLineBytes) {
      return false;
    }
    llvm::StringRef FirstKey;
    if (!isCanonicalSortedLine(Data, FirstKey)) {
      return false;
    }
    return true;
  }
  llvm::StringRef FirstKey;
  if (!isCanonicalSortedLine(Data.slice(0, FirstEnd), FirstKey)) {
    return false;
  }

  std::size_t LastEnd = Data.size();
  if (Data.back() == '\n') {
    if (LastEnd <= 1) {
      return false;
    }
    --LastEnd;
  }
  if (LastEnd == 0) {
    return false;
  }
  std::size_t LastPrevNL = llvm::StringRef::npos;
  const std::size_t LastSearchBegin =
      LastEnd > kMaxProbeLineBytes ? LastEnd - kMaxProbeLineBytes : 0;
  for (std::size_t I = LastEnd; I > LastSearchBegin; --I) {
    if (Data[I - 1] == '\n') {
      LastPrevNL = I - 1;
      break;
    }
  }
  if (LastPrevNL == llvm::StringRef::npos && LastSearchBegin > 0) {
    return false;
  }
  std::size_t LastStart =
      (LastPrevNL == llvm::StringRef::npos) ? 0 : LastPrevNL + 1;
  llvm::StringRef LastKey;
  if (!isCanonicalSortedLine(Data.slice(LastStart, LastEnd), LastKey)) {
    return false;
  }
  if (FirstKey > LastKey) {
    return false;
  }

  llvm::StringRef PrevKey = FirstKey;
  const std::size_t Size = Data.size();
  for (std::size_t I = 0; I < kSortedProbeSamples; ++I) {
    std::size_t Offset =
        (Size / kSortedProbeSamples) * I +
        ((Size % kSortedProbeSamples) * I) / kSortedProbeSamples;
    std::size_t Start = 0;
    if (Offset > 0) {
      std::size_t NL = findNewlineBounded(Data, Offset, kMaxProbeLineBytes);
      if (NL == llvm::StringRef::npos) {
        if (Size - Offset > kMaxProbeLineBytes) {
          return false;
        }
        continue;
      }
      if (NL + 1 >= Size) {
        continue;
      }
      Start = NL + 1;
    }
    if (Start >= Size) {
      continue;
    }
    std::size_t LineEnd = findNewlineBounded(Data, Start, kMaxProbeLineBytes);
    if (LineEnd == llvm::StringRef::npos) {
      if (Size - Start > kMaxProbeLineBytes) {
        return false;
      }
      LineEnd = Size;
    }
    llvm::StringRef Line = Data.slice(Start, LineEnd);
    llvm::StringRef Key;
    if (!isCanonicalSortedLine(Line, Key)) {
      return false;
    }
    if (PrevKey > Key) {
      return false;
    }
    PrevKey = Key;
  }
  if (PrevKey > LastKey) {
    return false;
  }
  return true;
}

void loadSignaturesMap(llvm::StringRef Data,
                       std::unordered_map<std::string, std::string> &Map) {
  std::size_t Pos = 0;
  while (Pos < Data.size()) {
    std::size_t LineEnd = findNewlineFrom(Data, Pos);
    bool HasNewline = LineEnd != llvm::StringRef::npos;
    if (!HasNewline) {
      LineEnd = Data.size();
    }
    llvm::StringRef Line = Data.slice(Pos, LineEnd);
    std::size_t Tab = Line.find('\t');
    if (Tab != llvm::StringRef::npos) {
      std::string NormalizedKey = normalizeTopicHex(Line.take_front(Tab));
      if (!NormalizedKey.empty()) {
        std::string EntrySig = Line.drop_front(Tab + 1).str();
        while (!EntrySig.empty() &&
               (EntrySig.back() == '\r' || EntrySig.back() == '\n' ||
                EntrySig.back() == ' ')) {
          EntrySig.pop_back();
        }
        // First line wins per topic within a file, matching unordered_map
        // emplace across files in priority order.
        Map.emplace(std::move(NormalizedKey), std::move(EntrySig));
      }
    }
    if (!HasNewline) {
      break;
    }
    Pos = LineEnd + 1;
  }
}

std::string makeSortedLookupTarget(llvm::StringRef NormalizedTopicHex) {
  std::string Target(kCanonicalSortedKeySize, '0');
  Target[0] = '0';
  Target[1] = 'x';
  if (NormalizedTopicHex.size() != kNormalizedTopicHexSize) {
    return {};
  }
  for (std::size_t I = 0; I < kNormalizedTopicHexSize; ++I) {
    char C = NormalizedTopicHex[I];
    if (C >= 'A' && C <= 'F') {
      C = static_cast<char>(C - 'A' + 'a');
    }
    Target[2 + I] = C;
  }
  return Target;
}

enum class SortedLookupKind { Found, NotFound, NeedFallback };

struct SortedLookupResult {
  SortedLookupKind Kind = SortedLookupKind::NotFound;
  std::string Value;
};

SortedLookupResult findFirstDuplicate(
    llvm::StringRef Data, std::size_t LineStart, std::size_t LineEnd,
    llvm::StringRef TargetKey, const std::string &LowerKey, bool HasLower,
    const std::string &UpperKey, bool HasUpper) {
  (void)LineEnd;
  std::size_t CurStart = LineStart;
  std::string Value;
  {
    std::size_t StartEnd = 0;
    std::size_t Next = 0;
    llvm::StringRef Line = lineAt(Data, CurStart, StartEnd, Next);
    Value = extractSignatureValue(Line);
  }
  while (CurStart > 0) {
    if (Data[CurStart - 1] != '\n') {
      return {SortedLookupKind::NeedFallback, {}};
    }
    std::size_t PrevEnd = CurStart - 1;
    std::size_t PrevNL = findLastNewlineBefore(Data, PrevEnd);
    std::size_t PrevStart =
        (PrevNL == llvm::StringRef::npos) ? 0 : PrevNL + 1;
    llvm::StringRef PrevLine = Data.slice(PrevStart, PrevEnd);
    llvm::StringRef PrevKey;
    if (!isCanonicalSortedLine(PrevLine, PrevKey)) {
      return {SortedLookupKind::NeedFallback, {}};
    }
    if (PrevKey > TargetKey) {
      return {SortedLookupKind::NeedFallback, {}};
    }
    if (HasLower && PrevKey < LowerKey) {
      return {SortedLookupKind::NeedFallback, {}};
    }
    if (HasUpper && PrevKey > UpperKey) {
      return {SortedLookupKind::NeedFallback, {}};
    }
    if (PrevKey < TargetKey) {
      break;
    }
    Value = extractSignatureValue(PrevLine);
    CurStart = PrevStart;
  }
  return {SortedLookupKind::Found, std::move(Value)};
}

SortedLookupResult linearScanSortedRange(
    llvm::StringRef Data, std::size_t Lo, std::size_t Hi,
    llvm::StringRef TargetKey, const std::string &LowerKey, bool HasLower,
    const std::string &UpperKey, bool HasUpper) {
  std::size_t Start = Lo;
  std::string PrevScannedKey;
  bool HasPrevScanned = false;
  while (Start < Hi) {
    if (Start >= Data.size()) {
      break;
    }
    std::size_t LineEnd = 0;
    std::size_t Next = 0;
    llvm::StringRef Line = lineAt(Data, Start, LineEnd, Next);
    llvm::StringRef Key;
    if (!isCanonicalSortedLine(Line, Key)) {
      return {SortedLookupKind::NeedFallback, {}};
    }
    if (HasLower && Key < LowerKey) {
      return {SortedLookupKind::NeedFallback, {}};
    }
    if (HasUpper && Key > UpperKey) {
      return {SortedLookupKind::NeedFallback, {}};
    }
    if (HasPrevScanned && Key < PrevScannedKey) {
      return {SortedLookupKind::NeedFallback, {}};
    }
    PrevScannedKey = Key.str();
    HasPrevScanned = true;
    if (Key == TargetKey) {
      return findFirstDuplicate(Data, Start, LineEnd, TargetKey, LowerKey,
                                HasLower, UpperKey, HasUpper);
    }
    if (Next <= Start) {
      break;
    }
    Start = Next;
  }
  return {SortedLookupKind::NotFound, {}};
}

SortedLookupResult binarySearchSortedFile(llvm::StringRef Data,
                                          llvm::StringRef TargetKey) {
  if (TargetKey.empty()) {
    return {SortedLookupKind::NotFound, {}};
  }
  std::size_t Lo = 0;
  std::size_t Hi = Data.size();
  std::string LowerKey;
  std::string UpperKey;
  bool HasLower = false;
  bool HasUpper = false;
  while (Lo < Hi) {
    std::size_t Mid = Lo + (Hi - Lo) / 2;
    std::size_t Aligned = 0;
    if (Mid > 0) {
      std::size_t NL = findNewlineFrom(Data, Mid);
      Aligned = (NL == llvm::StringRef::npos) ? Data.size() : NL + 1;
    }
    if (Aligned >= Hi) {
      return linearScanSortedRange(Data, Lo, Hi, TargetKey, LowerKey,
                                   HasLower, UpperKey, HasUpper);
    }
    std::size_t LineEnd = 0;
    std::size_t Next = 0;
    llvm::StringRef Line = lineAt(Data, Aligned, LineEnd, Next);
    llvm::StringRef Key;
    if (!isCanonicalSortedLine(Line, Key)) {
      return {SortedLookupKind::NeedFallback, {}};
    }
    if (HasLower && Key < LowerKey) {
      return {SortedLookupKind::NeedFallback, {}};
    }
    if (HasUpper && Key > UpperKey) {
      return {SortedLookupKind::NeedFallback, {}};
    }
    int Cmp = Key.compare(TargetKey);
    if (Cmp == 0) {
      return findFirstDuplicate(Data, Aligned, LineEnd, TargetKey, LowerKey,
                                HasLower, UpperKey, HasUpper);
    }
    if (Cmp < 0) {
      if (Next <= Aligned) {
        break;
      }
      LowerKey = Key.str();
      HasLower = true;
      Lo = Next;
    } else {
      UpperKey = Key.str();
      HasUpper = true;
      Hi = Aligned;
    }
  }
  return {SortedLookupKind::NotFound, {}};
}

} // namespace

struct ExternalEventSignatureFile {
  std::string Path;
  std::unique_ptr<llvm::MemoryBuffer> Buffer;
  bool SortedBinarySearch = false;
  bool MapLoaded = false;
  std::unordered_map<std::string, std::string> Map;
};

struct PathStatFingerprint {
  bool Exists = false;
  llvm::sys::fs::UniqueID UniqueID{0, 0};
  std::uint64_t Size = 0;
  llvm::sys::TimePoint<> LastModificationTime{};

  bool operator==(const PathStatFingerprint &Other) const {
    return Exists == Other.Exists && UniqueID == Other.UniqueID &&
           Size == Other.Size &&
           LastModificationTime == Other.LastModificationTime;
  }
};

PathStatFingerprint statPathFingerprint(const std::string &Path) {
  PathStatFingerprint Fingerprint;
  llvm::sys::fs::file_status Status;
  std::error_code EC = llvm::sys::fs::status(Path, Status);
  if (EC || Status.type() == llvm::sys::fs::file_type::status_error ||
      Status.type() == llvm::sys::fs::file_type::file_not_found) {
    return Fingerprint;
  }
  Fingerprint.Exists = true;
  Fingerprint.UniqueID = Status.getUniqueID();
  Fingerprint.Size = Status.getSize();
  Fingerprint.LastModificationTime = Status.getLastModificationTime();
  return Fingerprint;
}

std::optional<std::string> lookupExternalEventSignatureValue(
    const std::vector<std::string> &ResolvedPaths, const std::string &TopicHex) {
  const std::string NormalizedTopicHex = normalizeTopicHex(TopicHex);
  if (NormalizedTopicHex.empty()) {
    return std::nullopt;
  }

  struct ExternalEventSignaturesCache {
    std::mutex Mutex;
    std::vector<std::string> Paths;
    std::vector<PathStatFingerprint> Fingerprints;
    std::vector<std::shared_ptr<ExternalEventSignatureFile>> Files;
  };
  static ExternalEventSignaturesCache Cache;

  auto BuildFile =
      [](const std::string &Path) -> std::shared_ptr<ExternalEventSignatureFile> {
    llvm::ErrorOr<std::unique_ptr<llvm::MemoryBuffer>> BufferOrError =
        llvm::MemoryBuffer::getFile(Path, /*IsText=*/false,
                                    /*RequiresNullTerminator=*/false);
    if (!BufferOrError || !*BufferOrError) {
      return nullptr;
    }
    auto File = std::make_shared<ExternalEventSignatureFile>();
    File->Path = Path;
    File->Buffer = std::move(*BufferOrError);
    llvm::StringRef Data = File->Buffer->getBuffer();
    if (Data.size() <= kExternalFactsSmallFileThreshold) {
      loadSignaturesMap(Data, File->Map);
      File->MapLoaded = true;
      File->SortedBinarySearch = false;
    } else if (probeCanonicalSortedFile(Data)) {
      File->SortedBinarySearch = true;
      File->MapLoaded = false;
    } else {
      loadSignaturesMap(Data, File->Map);
      File->MapLoaded = true;
      File->SortedBinarySearch = false;
    }
    return File;
  };

  std::vector<PathStatFingerprint> CurrentFingerprints;
  CurrentFingerprints.reserve(ResolvedPaths.size());
  for (const std::string &Path : ResolvedPaths) {
    CurrentFingerprints.push_back(statPathFingerprint(Path));
  }

  std::vector<std::shared_ptr<ExternalEventSignatureFile>> Files;
  bool PathsMatch = false;
  {
    std::lock_guard<std::mutex> Lock(Cache.Mutex);
    PathsMatch = (Cache.Paths == ResolvedPaths &&
                  Cache.Fingerprints == CurrentFingerprints);
    if (PathsMatch) {
      Files = Cache.Files;
    }
  }
  if (!PathsMatch) {
    std::vector<std::shared_ptr<ExternalEventSignatureFile>> Loaded;
    Loaded.reserve(ResolvedPaths.size());
    for (const std::string &Path : ResolvedPaths) {
      if (auto File = BuildFile(Path)) {
        Loaded.push_back(std::move(File));
      }
    }
    {
      std::lock_guard<std::mutex> Lock(Cache.Mutex);
      if (Cache.Paths != ResolvedPaths ||
          Cache.Fingerprints != CurrentFingerprints) {
        Cache.Paths = ResolvedPaths;
        Cache.Fingerprints = CurrentFingerprints;
        Cache.Files = std::move(Loaded);
      }
      Files = Cache.Files;
    }
  }

  std::string SortedTarget;
  bool SortedTargetReady = false;
  for (const std::shared_ptr<ExternalEventSignatureFile> &File : Files) {
    bool UseSorted = false;
    {
      std::lock_guard<std::mutex> Lock(Cache.Mutex);
      UseSorted = File->SortedBinarySearch;
      if (!UseSorted) {
        auto It = File->Map.find(NormalizedTopicHex);
        if (It != File->Map.end()) {
          return It->second;
        }
        continue;
      }
    }
    if (!SortedTargetReady) {
      SortedTarget = makeSortedLookupTarget(NormalizedTopicHex);
      SortedTargetReady = true;
    }
    if (SortedTarget.empty()) {
      // TopicHex longer than 64 chars cannot match any 64-hex fact key.
      continue;
    }
    SortedLookupResult Result =
        binarySearchSortedFile(File->Buffer->getBuffer(), SortedTarget);
    if (Result.Kind == SortedLookupKind::Found) {
      return std::move(Result.Value);
    }
    if (Result.Kind == SortedLookupKind::NotFound) {
      continue;
    }
    // NeedFallback: parse this file into a full map without holding the cache
    // lock for the heavy work, then atomically downgrade this file and retry.
    std::unordered_map<std::string, std::string> LoadedMap;
    loadSignaturesMap(File->Buffer->getBuffer(), LoadedMap);
    std::lock_guard<std::mutex> Lock(Cache.Mutex);
    if (!File->MapLoaded) {
      File->Map = std::move(LoadedMap);
      File->MapLoaded = true;
    }
    File->SortedBinarySearch = false;
    auto It = File->Map.find(NormalizedTopicHex);
    if (It != File->Map.end()) {
      return It->second;
    }
  }
  return std::nullopt;
}

std::optional<BodyBuilder::KnownEventSpec> lookupExternalEventSignature(
    const std::string &TopicHex, unsigned IndexedCount,
    std::optional<unsigned> ConstDataWords) {
  // Optional external event signature DB (Gigahorse EventSignature.facts
  // format: "0x<64hex>\tEventName(type1,type2,...)"). Resolved from
  // NOTDEC_EVENT_SIGNATURES (colon-separated list with explicit OFF
  // semantics) or auto-detected relative to the executable.  Earlier paths
  // override later paths (Extra before Base).  Cached per resolved path list
  // and per-path stat fingerprints (existence/UniqueID/size/mtime) with a
  // mutex; cache is rebuilt when the path list or any file fingerprint changes.
  std::vector<std::string> ResolvedPaths = resolveEventSignaturesPaths();
  std::optional<std::string> Sig =
      lookupExternalEventSignatureValue(ResolvedPaths, TopicHex);
  if (Sig.has_value()) {
    llvm::StringRef SigRef(*Sig);
    std::size_t LParen = SigRef.find('(');
    if (LParen != llvm::StringRef::npos && SigRef.ends_with(")")) {
      llvm::StringRef EvName = SigRef.take_front(LParen);
      llvm::StringRef ArgList = SigRef.slice(LParen + 1, SigRef.size() - 1);
      // Require PascalCase identifier to avoid colliding with camelCase functions.
      bool ValidName = !EvName.empty() &&
                       std::isupper(static_cast<unsigned char>(EvName.front())) &&
                       llvm::all_of(EvName, [](char C) {
                         return std::isalnum(static_cast<unsigned char>(C)) ||
                                C == '_';
                       });
      if (ValidName) {
        llvm::SmallVector<llvm::StringRef, 8> RawTypes;
        if (!ArgList.empty()) {
          ArgList.split(RawTypes, ',');
        }
        const bool AllFixedScalar =
            llvm::all_of(RawTypes, isFixedScalarAbiType);
        const bool AllSupported = llvm::all_of(
            RawTypes, [](llvm::StringRef T) {
              return isFixedScalarAbiType(T) ||
                     isSupportedDynamicEventAbiType(T);
            });
        const bool HasDynamic = llvm::any_of(
            RawTypes, isSupportedDynamicEventAbiType);
        bool DynamicSafe = false;
        if (HasDynamic && AllSupported) {
          if (IndexedCount == 0) {
            // Condition 1: all parameters are non-indexed and supported,
            // with at least one dynamic type.  There is no indexed-position
            // ambiguity at all.
            // External .facts entries do not record which parameters are
            // marked `indexed`, so any IndexedCount > 0 could hide a dynamic
            // parameter in a topic (e.g. Payment(address, string indexed
            // memo)).  Dynamic events with indexed parameters must come from
            // the curated built-in table instead.
            unsigned DynamicNonIndexedParams = 0;
            for (llvm::StringRef Type : RawTypes) {
              if (isSupportedDynamicEventAbiType(Type)) {
                ++DynamicNonIndexedParams;
              }
            }
            const unsigned MinRequiredDataWords =
                static_cast<unsigned>(RawTypes.size()) +
                DynamicNonIndexedParams;
            DynamicSafe = !ConstDataWords.has_value() ||
                          *ConstDataWords >= MinRequiredDataWords;
          }
        }
        const bool FixedScalarMatch =
            ConstDataWords.has_value() && AllFixedScalar &&
            RawTypes.size() == IndexedCount + *ConstDataWords;
        // Pure-indexed static event: all parameters live in topics, so the
        // non-indexed data word count is legitimately 0 (or unknown when the
        // offset/len are passed through function arguments).
        const bool PureIndexedMatch =
            AllFixedScalar && RawTypes.size() == IndexedCount &&
            (!ConstDataWords.has_value() || *ConstDataWords == 0);
        if (DynamicSafe || FixedScalarMatch || PureIndexedMatch) {
          std::vector<KnownEventParam> Params;
          Params.reserve(RawTypes.size());
          for (std::size_t P = 0; P < RawTypes.size(); ++P) {
            Params.push_back(KnownEventParam{
                RawTypes[P].str(), "arg" + std::to_string(P),
                P < IndexedCount});
          }
          const unsigned DataWords =
              DynamicSafe ? 0u : ConstDataWords.value_or(0u);
          return KnownEventSpec{EvName.str(), std::move(Params), DataWords};
        }
      }
    }
  }
  return std::nullopt;
}

std::optional<BodyBuilder::KnownCustomErrorSpec> lookupKnownCustomErrorTable(
    llvm::StringRef Normalized) {
  struct Entry {
    const char *Selector;
    const char *Name;
    std::initializer_list<KnownCustomErrorParam> Params;
  };
  static const Entry kKnownCustomErrors[] = {
      {"118cdaa7", "OwnableUnauthorizedAccount",
       {{"address", "account"}}},
      {"1e4fbdf7", "OwnableInvalidOwner", {{"address", "owner"}}},
      {"e450d38c", "ERC20InsufficientBalance",
       {{"address", "sender"}, {"uint256", "balance"}, {"uint256", "needed"}}},
      {"96c6fd1e", "ERC20InvalidSender", {{"address", "sender"}}},
      {"ec442f05", "ERC20InvalidReceiver", {{"address", "receiver"}}},
      {"fb8f41b2", "ERC20InsufficientAllowance",
       {{"address", "spender"}, {"uint256", "allowance"}, {"uint256", "needed"}}},
      {"e602df05", "ERC20InvalidApprover", {{"address", "approver"}}},
      {"94280d62", "ERC20InvalidSpender", {{"address", "spender"}}},
      {"89c62b64", "ERC721InvalidOwner", {{"address", "owner"}}},
      {"7e273289", "ERC721NonexistentToken", {{"uint256", "tokenId"}}},
      {"64283d7b", "ERC721IncorrectOwner",
       {{"address", "sender"}, {"uint256", "tokenId"}, {"address", "owner"}}},
      {"73c6ac6e", "ERC721InvalidSender", {{"address", "sender"}}},
      {"64a0ae92", "ERC721InvalidReceiver", {{"address", "receiver"}}},
      {"177e802f", "ERC721InsufficientApproval",
       {{"address", "operator"}, {"uint256", "tokenId"}}},
      {"a9fbf51f", "ERC721InvalidApprover", {{"address", "approver"}}},
      {"5b08ba18", "ERC721InvalidOperator", {{"address", "operator"}}},
      {"9996b315", "AddressEmptyCode", {{"address", "target"}}},
      {"cd786059", "AddressInsufficientBalance", {{"address", "account"}}},
      {"1425ea42", "FailedInnerCall", {}},
      {"5274afe7", "SafeERC20FailedOperation", {{"address", "token"}}},
      {"f92ee8a9", "InvalidInitialization", {}},
      {"d7e6bcf8", "NotInitializing", {}},
      {"e07c8dba", "UUPSUnauthorizedCallContext", {}},
      {"aa1d49a4", "UUPSUnsupportedProxiableUUID", {{"bytes32", "slot"}}},
      {"4c9c8ce3", "ERC1967InvalidImplementation",
       {{"address", "implementation"}}},
      {"b398979f", "ERC1967NonPayable", {}},
      {"e2517d3f", "AccessControlUnauthorizedAccount",
       {{"address", "account"}, {"bytes32", "neededRole"}}},
      {"6697b232", "AccessControlBadConfirmation", {}},
      {"d93c0665", "EnforcedPause", {}},
      {"8dfc202b", "ExpectedPause", {}},
      {"3ee5aeb5", "ReentrancyGuardReentrantCall", {}},
      {"f645eedf", "ECDSAInvalidSignature", {}},
      {"fce698f7", "ECDSAInvalidSignatureLength", {{"uint256", "length"}}},
      {"d78bce0c", "ECDSAInvalidSignatureS", {{"bytes32", "s"}}},
      {"09bde339", "InvalidProof", {}},
      {"1f2a2005", "ZeroAmount", {}},
      {"62791302", "ERC2612ExpiredSignature", {{"uint256", "deadline"}}},
      {"4b800e46", "ERC2612InvalidSigner",
       {{"address", "signer"}, {"address", "owner"}}},
      {"b3512b0c", "InvalidShortString", {}},
  };
  const Entry *Matched = nullptr;
  for (const Entry &E : kKnownCustomErrors) {
    if (Normalized == E.Selector) {
      Matched = &E;
      break;
    }
  }
  if (Matched == nullptr) {
    return std::nullopt;
  }
  KnownCustomErrorSpec Spec{
      Matched->Name,
      std::vector<KnownCustomErrorParam>(Matched->Params.begin(),
                                         Matched->Params.end())};
  return Spec;
}

} // namespace notdec::backend::solidity::detail
