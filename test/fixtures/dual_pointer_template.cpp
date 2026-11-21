// Manual fixture for NOTDEC_LLVM2C_DUAL_PTR_TEMPLATE=1 (C++ mode): the backend
// then prints recovered DualPointerType fields as `Ptr<TLoad, TStore>` template
// specializations instead of collapsing them to one pointer type. Kept for
// hand-checking that mode; it is not part of the automated test suite.

struct st {
  int value;
  st *next;
};

template <typename TLoad, typename TStore> union Ptr {
  TLoad load;
  TStore store;
};

using IntPtrDual = Ptr<int *, long *>;
using NodeDual = Ptr<st *, int *>;

IntPtrDual g_int_dual;
NodeDual g_node_dual;

struct Holder {
  Ptr<int *, int *> direct;
  NodeDual named;
};
