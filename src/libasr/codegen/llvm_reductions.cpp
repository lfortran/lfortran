#include <cstdint>

#include <llvm/Config/llvm-config.h>
#if LLVM_VERSION_MAJOR >= 17
#include <llvm/TargetParser/Triple.h>
#else
#include <llvm/ADT/Triple.h>
#endif
#include <llvm/ADT/DenseMap.h>
#include <llvm/ADT/DenseSet.h>
#include <llvm/ADT/MapVector.h>
#include <llvm/ADT/SmallPtrSet.h>
#include <llvm/ADT/SmallSet.h>
#include <llvm/ADT/SmallVector.h>
#include <llvm/Analysis/LoopInfo.h>
#include <llvm/Analysis/ScalarEvolution.h>
#include <llvm/Analysis/LoopInfo.h>
#include <llvm/Analysis/ValueTracking.h>
#include <llvm/CodeGen/TargetSubtargetInfo.h>
#include <llvm/IR/Constants.h>
#include <llvm/IR/Function.h>
#include <llvm/IR/IRBuilder.h>
#include <llvm/IR/InstIterator.h>
#include <llvm/IR/Instructions.h>
#include <llvm/IR/IntrinsicInst.h>
#include <llvm/IR/Intrinsics.h>
#include <llvm/IR/Module.h>
#include <llvm/Target/TargetMachine.h>
#if defined(HAVE_TARGET_X86) && LLVM_VERSION_MAJOR >= 10
#include <llvm/IR/IntrinsicsX86.h>
#endif

#include <libasr/codegen/llvm_reductions.h>

#include <algorithm>
#include <utility>
#include <vector>

/*
Pairwise horizontal reductions of sums of squares.

A sum of the squares of components 0, 1 and 2 of a four element vector r,
computed for several vectors at once, is what `vhaddpd` computes, given the
squares r*r: two horizontal adds and one vertical add give the sums of four
vectors. SLP vectorizes such sums across the vectors instead, gathering one
component of each vector into a lane. How it places the vectors in lanes
depends on the LLVM version and the vector width: a transpose of four
vectors, two or eight lanes, partial sums of two lanes concatenated, or
differences taken before or after the gather.

So the rewrite does not match the shuffles. A root is a fast addition of
double vectors where every lane, followed through the additions and the
shuffles, is a sum of three squares. Each squared element is followed through
shuffles and fast elementwise operations to the vector elements it is
computed from. The three squares of a lane must be the same expression, one
element further on for each component; that expression on whole vectors is
r. The rewrite computes r for every lane and sums its squares with `vhaddpd`.

`vhaddpd` also adds component 3, so that component is replaced by a constant
zero unless every bit of it is known to be +0.0 or -0.0. The horizontal
add reads component 3 of values whose component 3 the original code may
never use, so the proof holds for any value there: a zero lane times a
finite constant is zero, but a zero lane times a computed value is not, as
the value may be an infinity or a NaN in that lane (0*Inf is NaN). The
rewrite runs after the vectorizer, only on x86 with AVX and only on a tree of
fast additions: an element added more than once is left unchanged.
*/

namespace LCompilers {

namespace {

using namespace llvm;

#if LLVM_VERSION_MAJOR >= 11

bool is_fast(Value *v) {
    return isa<FPMathOperator>(v)
        && cast<Instruction>(v)->getFastMathFlags().isFast();
}

// Whether the constant element index `at` is inside the vector type
// `type`. An index past the end makes the result poison.
bool in_range(ConstantInt *at, Type *type) {
    auto *vector = dyn_cast<FixedVectorType>(type);
    return vector && at->getValue().ult(vector->getNumElements());
}

// The squares that add up to one lane: each squared vector and its lane.
using Squares = SmallVector<std::pair<Value *, unsigned>, 3>;

// One node of a component expression, in preorder: a fast elementwise
// operation (`opcode`, its operands follow), or a leaf that reads element
// `lane` of the vector `leaf`.
struct Node {
    unsigned opcode = 0;
    Value *leaf = nullptr;
    unsigned lane = 0;
};

// A component expression is short, such as a difference of two positions.
// The bound keeps a shared subexpression from growing it.
const size_t max_component_nodes = 15;

// Express element `lane` of `v` as elementwise operations on elements of
// vectors of at least four doubles, looking through shuffles and element
// inserts and extracts. SLP places the elements of one component expression
// in different lanes and vectors, and sometimes subtracts before and
// sometimes after a shuffle; the expression is the same in every case.
bool lift(Value *v, unsigned lane, SmallVectorImpl<Node> &nodes) {
    if (nodes.size() >= max_component_nodes) {
        return false;
    }
    if (auto *shuffle = dyn_cast<ShuffleVectorInst>(v)) {
        if (lane >= shuffle->getShuffleMask().size()) {
            return false;
        }
        int m = shuffle->getShuffleMask()[lane];
        auto *source = dyn_cast<FixedVectorType>(
            shuffle->getOperand(0)->getType());
        if (!source) {
            return false;
        }
        unsigned n = source->getNumElements();
        return m >= 0 && lift(shuffle->getOperand(m < (int)n ? 0 : 1),
            (unsigned)m % n, nodes);
    }
    if (auto *insert = dyn_cast<InsertElementInst>(v)) {
        auto *at = dyn_cast<ConstantInt>(insert->getOperand(2));
        if (!at || !in_range(at, insert->getType())) {
            return false;
        }
        return at->getZExtValue() == lane
            ? lift(insert->getOperand(1), 0, nodes)
            : lift(insert->getOperand(0), lane, nodes);
    }
    if (auto *extract = dyn_cast<ExtractElementInst>(v)) {
        auto *at = dyn_cast<ConstantInt>(extract->getOperand(1));
        return at && in_range(at, extract->getOperand(0)->getType()) && lift(extract->getOperand(0), at->getZExtValue(), nodes);
    }
    auto *i = dyn_cast<Instruction>(v);
    if (i && is_fast(i) && (i->getOpcode() == Instruction::FAdd
            || i->getOpcode() == Instruction::FSub
            || i->getOpcode() == Instruction::FMul)) {
        Node node;
        node.opcode = i->getOpcode();
        nodes.push_back(node);
        return lift(i->getOperand(0), lane, nodes)
            && lift(i->getOperand(1), lane, nodes);
    }
    auto *vector = dyn_cast<FixedVectorType>(v->getType());
    if (!vector || vector->getNumElements() < 4
            || !vector->getElementType()->isDoubleTy()) {
        return false;
    }
    Node node;
    node.leaf = v;
    node.lane = lane;
    nodes.push_back(node);
    return true;
}

// Given components 0, 1 and 2 of one four element vector, in some order,
// return the lane of each leaf that holds component 0. Each component is
// the same expression on the same vectors, one lane further on.
bool component_bases(const SmallVectorImpl<Node> *components[3],
        SmallVectorImpl<unsigned> &bases) {
    const SmallVectorImpl<Node> &a = *components[0];
    for (unsigned k = 1; k < 3; k++) {
        if (components[k]->size() != a.size()) {
            return false;
        }
    }
    // The component of each expression, from the lane of its first leaf.
    unsigned first = 0;
    while (first < a.size() && a[first].leaf == nullptr) {
        first++;
    }
    if (first == a.size()) {
        return false;
    }
    unsigned low = a[first].lane;
    for (unsigned k = 1; k < 3; k++) {
        low = std::min(low, (*components[k])[first].lane);
    }
    unsigned component[3];
    bool seen[3] = {false, false, false};
    for (unsigned k = 0; k < 3; k++) {
        component[k] = (*components[k])[first].lane - low;
        if (component[k] > 2 || seen[component[k]]) {
            return false;
        }
        seen[component[k]] = true;
    }
    bases.clear();
    for (size_t j = 0; j < a.size(); j++) {
        if (a[j].leaf == nullptr) {
            for (unsigned k = 1; k < 3; k++) {
                const Node &b = (*components[k])[j];
                if (b.leaf != nullptr || b.opcode != a[j].opcode) {
                    return false;
                }
            }
            bases.push_back(0);
            continue;
        }
        if (a[j].lane < component[0]) {
            return false;
        }
        unsigned base = a[j].lane - component[0];
        for (unsigned k = 1; k < 3; k++) {
            const Node &b = (*components[k])[j];
            if (b.leaf != a[j].leaf || b.lane != base + component[k]) {
                return false;
            }
        }
        bases.push_back(base);
    }
    return true;
}

// The second operand of a shuffle that reads only its first.
Value *unused(Value *v) {
#if LLVM_VERSION_MAJOR >= 12
    return PoisonValue::get(v->getType());
#else
    return UndefValue::get(v->getType());
#endif
}

// Build the four element vector whose components 0, 1 and 2 are the
// expression `nodes` (starting at `next`), with leaf `j` read from lanes
// bases[j] to bases[j] + 3. A lane past the end of a leaf is poison.
Value *emit(IRBuilder<> &builder, const SmallVectorImpl<Node> &nodes,
        const SmallVectorImpl<unsigned> &bases, size_t &next) {
    size_t j = next++;
    const Node &node = nodes[j];
    if (node.leaf == nullptr) {
        Value *a = emit(builder, nodes, bases, next);
        Value *b = emit(builder, nodes, bases, next);
        return builder.CreateBinOp((Instruction::BinaryOps)node.opcode, a, b);
    }
    unsigned n = cast<FixedVectorType>(node.leaf->getType())
        ->getNumElements();
    if (n == 4 && bases[j] == 0) {
        return node.leaf;
    }
    SmallVector<int, 4> mask;
    for (unsigned l = 0; l < 4; l++) {
        mask.push_back(bases[j] + l < n ? (int)(bases[j] + l) : -1);
    }
    return builder.CreateShuffleVector(node.leaf, unused(node.leaf), mask);
}

// A sum of three squares has two additions and the shuffles between them.
const size_t max_sum_nodes = 32;

// A fast multiply of a value by itself.
bool match_square(Value *v, Value *&x) {
    auto *mul = dyn_cast<Instruction>(v);
    if (!mul || mul->getOpcode() != Instruction::FMul || !is_fast(mul)) {
        return false;
    }
    if (mul->getOperand(0) != mul->getOperand(1)) {
        return false;
    }
    x = mul->getOperand(0);
    return true;
}

// Collect the squares that add up to element `lane` of `v`: through fast
// additions and shuffles down to fast squares. Each square is returned as the
// squared vector and the lane of it. Returns false if anything else is
// added, or if an element is reached twice: the sum is then a DAG, and
// counting that element once would drop a repeated term (s + s is 2*s).
// Stops at a fourth square or past `max_sum_nodes` elements, so a long chain
// of additions, each of which is tried as a root, is not walked to its end.
bool collect_squares(Value *v, unsigned lane, Squares &squares,
        DenseSet<std::pair<Value *, unsigned>> &seen) {
    if (seen.size() >= max_sum_nodes || !seen.insert({v, lane}).second) {
        return false;
    }
    if (auto *shuffle = dyn_cast<ShuffleVectorInst>(v)) {
        int m = shuffle->getShuffleMask()[lane];
        auto *source = dyn_cast<FixedVectorType>(
            shuffle->getOperand(0)->getType());
        if (!source) {
            return false;
        }
        unsigned n = source->getNumElements();
        return m >= 0 && collect_squares(
            shuffle->getOperand(m < (int)n ? 0 : 1), (unsigned)m % n,
            squares, seen);
    }
    auto *i = dyn_cast<Instruction>(v);
    if (i && i->getOpcode() == Instruction::FAdd && is_fast(i)) {
        return collect_squares(i->getOperand(0), lane, squares, seen)
            && collect_squares(i->getOperand(1), lane, squares, seen);
    }
    Value *x = nullptr;
    if (!match_square(v, x)) {
        return false;
    }
    squares.push_back({x, lane});
    return squares.size() <= 3;
}

// A root is a fast addition of double vectors (two to eight lanes) where
// every lane is a sum of exactly three squares. The shuffles that feed it
// are part of the sum, so the additions below a root are not roots.
bool is_root(Instruction &i, SmallVectorImpl<Squares> &lanes) {
    auto *vector = dyn_cast<FixedVectorType>(i.getType());
    if (i.getOpcode() != Instruction::FAdd || !is_fast(&i) || !vector
            || !vector->getElementType()->isDoubleTy()
            || vector->getNumElements() < 2 || vector->getNumElements() > 8) {
        return false;
    }
    lanes.clear();
    for (unsigned lane = 0; lane < vector->getNumElements(); lane++) {
        Squares squares;
        DenseSet<std::pair<Value *, unsigned>> seen;
        if (!collect_squares(&i, lane, squares, seen) || squares.size() != 3) {
            return false;
        }
        lanes.push_back(squares);
    }
    return true;
}

// Whether element `lane` of `v` is known to be +0.0 or -0.0 (a scalar is
// element 0 of itself).
//
// The facts are the greatest fixed point of the rules below: every element
// reachable from the query is first assumed to be zero, and the assumption is
// dropped for each element with an operand element that is not zero, and
// then for each element that uses one whose assumption was dropped. A cycle
// through phis is therefore zero only if every value that enters the cycle
// is zero and every operation on it keeps the element zero, which is
// induction over the iterations of the loop.
class LaneZero {
public:
    bool is_zero(Value *v, unsigned lane) {
        Element root{v, lane};
        size_t first = nodes.size();
        if (!add(root)) {
            return constant_is_zero(v, lane);
        }
        // The elements of earlier queries are final, and none of them uses
        // a new one. A new element is not zero if an operand outside the new
        // ones is not, and then neither is any new element that uses it.
        SmallVector<unsigned, 16> work;
        for (size_t j = first; j < nodes.size(); j++) {
            Node &node = nodes[j];
            bool zero = !node.operands.empty();
            for (const Element &e : node.operands) {
                auto it = index.find(e);
                if (it == index.end()) {
                    zero = zero && constant_is_zero(e.first, e.second);
                } else if (it->second >= first) {
                    nodes[it->second].users.push_back(j);
                } else {
                    zero = zero && nodes[it->second].zero;
                }
            }
            if (!zero) {
                node.zero = false;
                work.push_back(j);
            }
        }
        while (!work.empty()) {
            for (unsigned user : nodes[work.pop_back_val()].users) {
                if (nodes[user].zero) {
                    nodes[user].zero = false;
                    work.push_back(user);
                }
            }
        }
        return nodes[index[root]].zero;
    }

private:
    using Element = std::pair<Value *, unsigned>;

    // The element is zero if it has operand elements and every one of them
    // is zero. `users` are the elements that have this one as an operand.
    struct Node {
        SmallVector<Element, 3> operands;
        SmallVector<unsigned, 2> users;
        bool zero = true;
    };

    std::vector<Node> nodes;
    DenseMap<Element, unsigned> index;

    // A constant element that is +0.0 or -0.0, or an integer zero.
    static bool constant_is_zero(Value *v, unsigned lane) {
        auto *c = dyn_cast<Constant>(v);
        if (!c) {
            return false;
        }
        if (c->getType()->isVectorTy()) {
            c = c->getAggregateElement(lane);
        } else if (lane != 0) {
            return false;
        }
        if (!c || isa<UndefValue>(c)) {
            return false;
        }
        if (auto *fp = dyn_cast<ConstantFP>(c)) {
            return fp->isZero();
        }
        return c->isNullValue();
    }

    // A constant element that is finite: 0 times it is zero.
    static bool finite_constant_lane(Value *v, unsigned lane) {
        auto *c = dyn_cast<Constant>(v);
        if (!c) {
            return false;
        }
        if (c->getType()->isVectorTy()) {
            c = c->getAggregateElement(lane);
        } else if (lane != 0) {
            return false;
        }
        auto *fp = dyn_cast_or_null<ConstantFP>(c);
        if (!fp) {
            return false;
        }
        return fp->getValueAPF().isFinite();
    }

    static unsigned width(Type *type) {
        auto *vector = dyn_cast<FixedVectorType>(type);
        return vector ? vector->getNumElements() : 1;
    }

    // The operand elements that decide element `lane` of instruction `i`, or
    // false if the element is not known to be zero whatever its operands are.
    bool rule(Instruction *i, unsigned lane, Node &node) const {
        auto same = [&](Value *v) { node.operands.push_back({v, lane}); };
        switch (i->getOpcode()) {
            case Instruction::FAdd:
            case Instruction::FSub:
                same(i->getOperand(0));
                same(i->getOperand(1));
                return true;
            case Instruction::FMul: {
                Value *a = i->getOperand(0);
                Value *b = i->getOperand(1);
                // A zero times a finite constant is zero. A zero times a
                // computed value is not: the value may be an infinity or a
                // NaN in a lane the original code never reads, and vhaddpd
                // would read it. So the product is zero if both factors
                // are, or if one is and the other is a finite constant.
                if (finite_constant_lane(a, lane)) {
                    same(b);
                } else if (finite_constant_lane(b, lane)) {
                    same(a);
                } else {
                    same(a);
                    same(b);
                }
                return true;
            }
            case Instruction::FNeg:
                same(i->getOperand(0));
                return true;
            case Instruction::Select:
                same(i->getOperand(1));
                same(i->getOperand(2));
                return true;
            case Instruction::PHI:
                for (Value *incoming : cast<PHINode>(i)->incoming_values()) {
                    same(incoming);
                }
                return true;
            case Instruction::ShuffleVector: {
                auto *shuffle = cast<ShuffleVectorInst>(i);
                if (lane >= shuffle->getShuffleMask().size()) {
                    return false;
                }
                int m = shuffle->getShuffleMask()[lane];
                if (m < 0) {
                    return false;
                }
                unsigned n = width(shuffle->getOperand(0)->getType());
                node.operands.push_back({shuffle->getOperand(m < (int)n ? 0 : 1),
                    (unsigned)m % n});
                return true;
            }
            case Instruction::InsertElement: {
                auto *at = dyn_cast<ConstantInt>(i->getOperand(2));
                if (!at || !in_range(at, i->getType())) {
                    return false;
                }
                if (at->getZExtValue() == lane) {
                    node.operands.push_back({i->getOperand(1), 0});
                } else {
                    same(i->getOperand(0));
                }
                return true;
            }
            case Instruction::ExtractElement: {
                auto *at = dyn_cast<ConstantInt>(i->getOperand(1));
                if (!at || lane != 0
                        || !in_range(at, i->getOperand(0)->getType())) {
                    return false;
                }
                node.operands.push_back({i->getOperand(0),
                    (unsigned)at->getZExtValue()});
                return true;
            }
            case Instruction::BitCast:
                // Only a cast between floating point elements of the same
                // width keeps the meaning of a zero element.
                if (width(i->getType()) != width(i->getOperand(0)->getType())
                        || !i->getType()->getScalarType()->isFloatingPointTy()
                        || !i->getOperand(0)->getType()->getScalarType()
                            ->isFloatingPointTy()) {
                    return false;
                }
                same(i->getOperand(0));
                return true;
            default:
                return false;
        }
    }

    // Add the elements reachable from `root` to the graph. Returns false if
    // `root` is not an instruction.
    bool add(const Element &root) {
        if (!isa<Instruction>(root.first)) {
            return false;
        }
        SmallVector<Element, 16> work;
        work.push_back(root);
        while (!work.empty()) {
            Element e = work.pop_back_val();
            auto *i = dyn_cast<Instruction>(e.first);
            if (!i || index.count(e)) {
                continue;
            }
            index[e] = nodes.size();
            Node node;
            if (!rule(i, e.second, node)) {
                node.operands.clear();
            }
            for (const Element &operand : node.operands) {
                work.push_back(operand);
            }
            nodes.push_back(node);
        }
        return true;
    }
};

Function *hadd_pd(Module &m) {
#ifdef HAVE_TARGET_X86
#if LLVM_VERSION_MAJOR >= 20
    return Intrinsic::getOrInsertDeclaration(&m,
        Intrinsic::x86_avx_hadd_pd_256);
#else
    return Intrinsic::getDeclaration(&m, Intrinsic::x86_avx_hadd_pd_256);
#endif
#else
    (void)m;
    return nullptr;
#endif
}

// Whether `f` is compiled for x86 with AVX.
bool has_avx(const Function &f, const TargetMachine &tm) {
    const Triple &triple = tm.getTargetTriple();
    if (triple.getArch() != Triple::x86 && triple.getArch() != Triple::x86_64) {
        return false;
    }
    // The subtarget the code generator uses for `f`: its target-cpu and
    // target-features attributes over the defaults of `tm`. A CPU implies
    // its features, so the attribute alone does not tell whether AVX is on.
    return tm.getSubtargetImpl(f)->checkFeatures("+avx");
}

#endif // LLVM_VERSION_MAJOR >= 11

} // namespace

bool may_recombine_horizontal_reductions(const llvm::Function &f,
        const llvm::TargetMachine &tm) {
#if LLVM_VERSION_MAJOR >= 11
    if (f.isDeclaration() || !has_avx(f, tm)) {
        return false;
    }
    // Every rewrite starts from a root. The late cleanup only turns the
    // squared values into vectors the rewrite can read components from
    // (before it, SLP inserts scalars loaded from a stack slot), so only
    // the root is looked for here.
    llvm::SmallVector<Squares, 8> lanes;
    for (const llvm::BasicBlock &block : f) {
        for (const llvm::Instruction &i : block) {
            if (is_root(const_cast<llvm::Instruction &>(i), lanes)) {
                return true;
            }
        }
    }
    return false;
#else
    (void)f;
    (void)tm;
    return false;
#endif
}

bool recombine_horizontal_reductions(llvm::Function &f,
        const llvm::TargetMachine &tm) {
#if LLVM_VERSION_MAJOR >= 11
    if (!has_avx(f, tm)) {
        return false;
    }
    // Collect candidates first: rewriting inserts instructions.
    llvm::SmallVector<llvm::Instruction *, 4> roots;
    llvm::SmallVector<Squares, 8> lanes;
    for (llvm::BasicBlock &block : f) {
        for (llvm::Instruction &i : block) {
            if (is_root(i, lanes)) {
                roots.push_back(&i);
            }
        }
    }
    bool changed = false;
    for (llvm::Instruction *root : roots) {
        if (!is_root(*root, lanes)) {
            continue;
        }
        // Each lane of the root sums components 0, 1 and 2 of one vector
        // expression. Find that expression for every lane.
        llvm::SmallVector<llvm::SmallVector<Node, 8>, 8> expressions;
        llvm::SmallVector<llvm::SmallVector<unsigned, 8>, 8> bases;
        bool ok = true;
        for (Squares &squares : lanes) {
            llvm::SmallVector<Node, 8> components[3];
            const llvm::SmallVectorImpl<Node> *pointers[3];
            for (unsigned k = 0; k < 3 && ok; k++) {
                ok = lift(squares[k].first, squares[k].second, components[k]);
                pointers[k] = &components[k];
            }
            llvm::SmallVector<unsigned, 8> lane_bases;
            if (!ok || !component_bases(pointers, lane_bases)) {
                ok = false;
                break;
            }
            expressions.push_back(components[0]);
            bases.push_back(lane_bases);
        }
        llvm::Function *hadd = ok ? hadd_pd(*f.getParent()) : nullptr;
        if (!hadd) {
            continue;
        }
        llvm::IRBuilder<> builder(root);
        builder.setFastMathFlags(root->getFastMathFlags());
        LaneZero zeros;
        llvm::SmallVector<llvm::Value *, 8> squares;
        for (size_t j = 0; j < expressions.size(); j++) {
            size_t next = 0;
            llvm::Value *r = emit(builder, expressions[j], bases[j], next);
            llvm::Value *square = builder.CreateFMul(r, r);
            if (!zeros.is_zero(r, 3)) {
                // vhaddpd also adds component 3. A bitwise and does not
                // clear a poison lane, so take lanes 0, 1 and 2 from the
                // square and lane 3 from a constant zero.
                square = builder.CreateShuffleVector(square,
                    llvm::Constant::getNullValue(r->getType()),
                    llvm::ArrayRef<int>{0, 1, 2, 4});
            }
            squares.push_back(square);
        }
        // Four lanes at a time: two horizontal adds and one vertical add
        // give the four sums. A group with fewer lanes repeats its first.
        llvm::SmallVector<llvm::Value *, 2> groups;
        for (size_t g = 0; g < squares.size(); g += 4) {
            llvm::Value *x[4];
            for (size_t j = 0; j < 4; j++) {
                x[j] = squares[g + j < squares.size() ? g + j : g];
            }
            llvm::Value *t0 = builder.CreateCall(hadd, {x[0], x[1]});
            llvm::Value *t1 = builder.CreateCall(hadd, {x[2], x[3]});
            llvm::Value *y0 = builder.CreateShuffleVector(t0, t1,
                llvm::ArrayRef<int>{2, 3, 4, 5});
            llvm::Value *y1 = builder.CreateShuffleVector(t0, t1,
                llvm::ArrayRef<int>{0, 1, 6, 7});
            groups.push_back(builder.CreateFAdd(y0, y1));
        }
        llvm::Value *sum = groups[0];
        if (squares.size() != 4) {
            llvm::SmallVector<int, 8> mask;
            for (size_t j = 0; j < squares.size(); j++) {
                mask.push_back((int)j);
            }
            sum = builder.CreateShuffleVector(groups[0], groups.size() > 1
                ? groups[1] : unused(groups[0]), mask);
        }
        root->replaceAllUsesWith(sum);
        changed = true;
    }
    return changed;
#else
    (void)f;
    (void)tm;
    return false;
#endif
}

bool narrow_widened_comparisons(llvm::Function &f, const llvm::LoopInfo &loops,
        llvm::ScalarEvolution &se) {
#if LLVM_VERSION_MAJOR >= 17
    struct Comparison {
        llvm::ICmpInst *compare;
        llvm::Value *narrow, *wide;
        llvm::Instruction *preheader_end;
    };
    llvm::SmallVector<Comparison, 4> comparisons;
    for (llvm::Instruction &i : llvm::instructions(f)) {
        auto *compare = llvm::dyn_cast<llvm::ICmpInst>(&i);
        const llvm::Loop *loop = loops.getLoopFor(i.getParent());
        if (!compare || !compare->isEquality() || !loop || !loop->isInnermost()
                || !loop->getLoopPreheader()) {
            continue;
        }
        for (unsigned k = 0; k < 2; k++) {
            auto *extension = llvm::dyn_cast<llvm::CastInst>(compare->getOperand(k));
            llvm::Value *wide = compare->getOperand(1 - k);
            if (!extension || !(llvm::isa<llvm::ZExtInst>(extension)
                        || llvm::isa<llvm::SExtInst>(extension))
                    || !llvm::isa<llvm::LoadInst>(extension->getOperand(0))
                    || !extension->getType()->isIntegerTy()
                    || loop->isLoopInvariant(extension)
                    || llvm::isa<llvm::Constant>(wide)
                    || !loop->isLoopInvariant(wide)) {
                continue;
            }
            // The comparison is equivalent if the extension can yield `wide`
            unsigned bits = extension->getOperand(0)->getType()->getIntegerBitWidth();
            const llvm::SCEV *value = se.getSCEV(wide);
            bool fits = llvm::isa<llvm::ZExtInst>(extension)
                ? se.getUnsignedRangeMax(value).getActiveBits() <= bits
                : se.getSignedRangeMax(value).getSignificantBits() <= bits
                    && se.getSignedRangeMin(value).getSignificantBits() <= bits;
            if (fits) {
                comparisons.push_back({compare, extension->getOperand(0), wide,
                    loop->getLoopPreheader()->getTerminator()});
                break;
            }
        }
    }
    for (const Comparison &c : comparisons) {
        llvm::Value *wide = llvm::IRBuilder<>(c.preheader_end).CreateTrunc(
            c.wide, c.narrow->getType());
        c.compare->setOperand(0, c.narrow);
        c.compare->setOperand(1, wide);
#if LLVM_VERSION_MAJOR >= 20
        c.compare->setSameSign(false);
#endif
    }
    return !comparisons.empty();
#else
    (void)f;
    (void)loops;
    (void)se;
    return false;
#endif
}

/*
Array descriptors read as vectors.

The SLP vectorizer reads neighboring fields of an array descriptor, such as the
extent and the stride of a dimension, with one vector load. The caller has just
stored these fields one by one, and a processor cannot forward two stores to one
load: the load waits until both stores have reached the cache, over 10 cycles,
which is longer than many small procedures with assumed-shape dummy arguments
take. Scalar loads are forwarded.
*/
void split_descriptor_loads(llvm::Function &f) {
#if LLVM_VERSION_MAJOR >= 15
    const unsigned max_fields = 4;
    auto accesses_descriptor = [](const llvm::Instruction &i) {
        const llvm::MDNode *tag = i.getMetadata(llvm::LLVMContext::MD_tbaa);
        if (!tag || tag->getNumOperands() < 2) {
            return false;
        }
        auto *type = llvm::dyn_cast<llvm::MDNode>(tag->getOperand(1));
        if (!type || type->getNumOperands() == 0) {
            return false;
        }
        auto *name = llvm::dyn_cast<llvm::MDString>(type->getOperand(0));
        return name && name->getString() == "descriptor";
    };
    llvm::SmallVector<llvm::LoadInst *, 8> loads;
    for (llvm::Instruction &i : llvm::instructions(f)) {
        auto *load = llvm::dyn_cast<llvm::LoadInst>(&i);
        if (!load || !load->isSimple() || !accesses_descriptor(*load)) {
            continue;
        }
        auto *type = llvm::dyn_cast<llvm::FixedVectorType>(load->getType());
        if (type && type->getNumElements() <= max_fields
                && (type->getElementType()->isIntegerTy(64)
                    || type->getElementType()->isPointerTy())) {
            loads.push_back(load);
        }
    }
    const llvm::DataLayout &layout = f.getParent()->getDataLayout();
    for (llvm::LoadInst *load : loads) {
        auto *type = llvm::cast<llvm::FixedVectorType>(load->getType());
        llvm::Type *field_type = type->getElementType();
        const uint64_t field_size = layout.getTypeStoreSize(field_type);
        llvm::IRBuilder<> builder(load);
        llvm::SmallVector<llvm::Value *, max_fields> fields;
        for (unsigned i = 0; i < type->getNumElements(); i++) {
            llvm::Value *address = builder.CreateConstInBoundsGEP1_64(
                field_type, load->getPointerOperand(), i);
            llvm::LoadInst *field = builder.CreateAlignedLoad(field_type,
                address, llvm::commonAlignment(load->getAlign(), i * field_size));
            field->setAAMetadata(load->getAAMetadata());
            fields.push_back(field);
        }
        // Truncated fields may be read as elements of the fields cast to a
        // vector of smaller integers
        auto replace_truncations = [&](llvm::BitCastInst *cast) {
            auto *parts = llvm::dyn_cast<llvm::FixedVectorType>(cast->getType());
            if (!parts || !parts->getElementType()->isIntegerTy()
                    || !field_type->isIntegerTy() || !layout.isLittleEndian()
                    || parts->getNumElements() % fields.size() != 0) {
                return;
            }
            const uint64_t per_field = parts->getNumElements() / fields.size();
            const uint64_t bits = parts->getScalarSizeInBits();
            for (llvm::User *user : llvm::make_early_inc_range(cast->users())) {
                auto *extract = llvm::dyn_cast<llvm::ExtractElementInst>(user);
                auto *index = extract ? llvm::dyn_cast<llvm::ConstantInt>(
                    extract->getIndexOperand()) : nullptr;
                if (!index || index->getZExtValue() >= parts->getNumElements()) {
                    continue;
                }
                const uint64_t part = index->getZExtValue();
                builder.SetInsertPoint(extract);
                extract->replaceAllUsesWith(builder.CreateTrunc(builder.CreateLShr(
                    fields[part / per_field], (part % per_field) * bits),
                    parts->getElementType()));
                extract->eraseFromParent();
            }
            if (cast->use_empty()) {
                cast->eraseFromParent();
            }
        };
        for (llvm::User *user : llvm::make_early_inc_range(load->users())) {
            if (auto *extract = llvm::dyn_cast<llvm::ExtractElementInst>(user)) {
                auto *index = llvm::dyn_cast<llvm::ConstantInt>(
                    extract->getIndexOperand());
                if (index && index->getZExtValue() < fields.size()) {
                    extract->replaceAllUsesWith(fields[index->getZExtValue()]);
                    extract->eraseFromParent();
                }
            } else if (auto *cast = llvm::dyn_cast<llvm::BitCastInst>(user)) {
                replace_truncations(cast);
            } else if (auto *store = llvm::dyn_cast<llvm::StoreInst>(user)) {
                if (!store->isSimple()) {
                    continue;
                }
                builder.SetInsertPoint(store);
                for (unsigned i = 0; i < fields.size(); i++) {
                    llvm::Value *address = builder.CreateConstInBoundsGEP1_64(
                        field_type, store->getPointerOperand(), i);
                    builder.CreateAlignedStore(fields[i], address,
                        llvm::commonAlignment(store->getAlign(), i * field_size))
                        ->setAAMetadata(store->getAAMetadata());
                }
                store->eraseFromParent();
            }
        }
        if (!load->use_empty()) {
            builder.SetInsertPoint(load);
            llvm::Value *vector = llvm::PoisonValue::get(type);
            for (unsigned i = 0; i < fields.size(); i++) {
                vector = builder.CreateInsertElement(vector, fields[i], i);
            }
            load->replaceAllUsesWith(vector);
        }
        load->eraseFromParent();
    }
#else
    (void)f;
#endif
}

/*
Short vectors read from dummy arguments.

A procedure such as

    pure function length(x) result(l)
        real(dp), intent(in) :: x(3)
        l = sqrt(x(1)**2 + x(2)**2 + x(3)**2)
    end function

is called with a vector that the caller has just computed element by element.
The SLP vectorizer reads two of the elements with one load, which waits for the
stores of the caller like the descriptor loads above. The saved instructions do
not pay for that. The code generator merges neighboring scalar loads that feed
a vector, so the loads cannot be split later: SLP must not see them as simple
loads. They are `unordered` while the vectorizers run, which has no effect on
the generated code of an aligned scalar load, and simple again afterwards.

Only loads outside of loops qualify, of exactly three elements of an argument:
SLP can combine only two of them, and a third operation remains. Two or four
elements fill a vector, and procedures that read more, such as the vertices of
a cell, gain from SLP.
*/
bool protect_short_vector_loads(llvm::Function &f, const llvm::LoopInfo &loops) {
#if LLVM_VERSION_MAJOR >= 17
    const size_t n_elements = 3;
    auto get_argument = [](const llvm::Value *address) -> const llvm::Value * {
        const llvm::Value *base = llvm::getUnderlyingObject(address);
        if (llvm::isa<llvm::Argument>(base)) {
            return base;
        }
        // The data of an array that a descriptor in an argument describes
        auto *data = llvm::dyn_cast<llvm::LoadInst>(base);
        return data && llvm::isa<llvm::Argument>(
            llvm::getUnderlyingObject(data->getPointerOperand())) ? base : nullptr;
    };
    const llvm::DataLayout &layout = f.getParent()->getDataLayout();
    llvm::MapVector<const llvm::Value *, llvm::SmallVector<llvm::LoadInst *, 4>> vectors;
    for (llvm::BasicBlock &block : f) {
        if (loops.getLoopFor(&block)) {
            continue;
        }
        for (llvm::Instruction &i : block) {
            auto *load = llvm::dyn_cast<llvm::LoadInst>(&i);
            if (!load || !load->isSimple() || !(load->getType()->isDoubleTy()
                    || load->getType()->isFloatTy()) || load->getAlign().value()
                        < layout.getTypeStoreSize(load->getType())) {
                continue;
            }
            if (const llvm::Value *argument = get_argument(load->getPointerOperand())) {
                vectors[argument].push_back(load);
            }
        }
    }
    bool changed = false;
    for (auto &[argument, loads] : vectors) {
        // An element may be read on several paths
        llvm::SmallSet<std::pair<const llvm::Value *, int64_t>, 8> elements;
        for (llvm::LoadInst *load : loads) {
            int64_t offset = 0;
            const llvm::Value *base = llvm::GetPointerBaseWithConstantOffset(
                load->getPointerOperand(), offset, layout);
            elements.insert({base, offset});
        }
        if (elements.size() != n_elements) {
            continue;
        }
        for (llvm::LoadInst *load : loads) {
            load->setAtomic(llvm::AtomicOrdering::Unordered);
        }
        changed = true;
    }
    return changed;
#else
    (void)f;
    (void)loops;
    return false;
#endif
}

void unprotect_short_vector_loads(llvm::Function &f) {
#if LLVM_VERSION_MAJOR >= 17
    // LFortran generates no other unordered loads
    for (llvm::Instruction &i : llvm::instructions(f)) {
        auto *load = llvm::dyn_cast<llvm::LoadInst>(&i);
        if (load && load->getOrdering() == llvm::AtomicOrdering::Unordered) {
            load->setAtomic(llvm::AtomicOrdering::NotAtomic);
        }
    }
#else
    (void)f;
#endif
}

/*
Accumulated products.

Each iteration of `s = s + a(k)*b(k)` waits for the sum of the previous one,
so the loop advances by the latency of the operation that takes `s`: an
addition takes 2 or 3 cycles on current x86 processors, a fused multiply-add
4. Fusing them makes such a scalar loop up to 1.3 times slower (GCC avoids it
with -mtune-ctrl=avoid_fma_chains). The product is computed ahead of the sum
in either case.

The additions of a chain lead from the value of a phi node back to it. An
addition is only fused if it allows contraction, unless the target machine
fuses everything, as it does with fast math, where llvm.arithmetic.fence keeps
the product apart.
*/
void separate_accumulated_products(llvm::Function &f,
        const llvm::TargetMachine &tm) {
#if LLVM_VERSION_MAJOR >= 13
    if (f.isDeclaration() || !tm.getTargetTriple().isX86()) {
        return;
    }
    const unsigned max_chain_length = 32;
    llvm::SmallVector<llvm::BinaryOperator *, 8> additions;
    auto as_addition = [](llvm::Value *v) -> llvm::BinaryOperator * {
        auto *op = llvm::dyn_cast<llvm::BinaryOperator>(v);
        return op && (op->getOpcode() == llvm::Instruction::FAdd
            || op->getOpcode() == llvm::Instruction::FSub) ? op : nullptr;
    };
    auto is_product = [](llvm::Value *v) {
        auto *op = llvm::dyn_cast<llvm::BinaryOperator>(v);
        return op && op->getOpcode() == llvm::Instruction::FMul && op->hasOneUse();
    };
    for (llvm::BasicBlock &block : f) {
        for (llvm::PHINode &phi : block.phis()) {
            if (!phi.getType()->isFloatTy() && !phi.getType()->isDoubleTy()) {
                continue;
            }
            for (llvm::Value *incoming : phi.incoming_values()) {
                llvm::SmallVector<llvm::BinaryOperator *, 8> chain;
                llvm::Value *v = incoming;
                while (v != &phi && chain.size() < max_chain_length) {
                    llvm::BinaryOperator *addition = as_addition(v);
                    if (!addition) {
                        break;
                    }
                    chain.push_back(addition);
                    // The accumulator is the operand that is not a product;
                    // `x - s` does not accumulate in `s`
                    v = addition->getOperand(0);
                    if (addition->getOpcode() == llvm::Instruction::FAdd
                            && v != &phi && (is_product(v)
                                || addition->getOperand(1) == &phi)) {
                        v = addition->getOperand(1);
                    }
                }
                if (v == &phi) {
                    additions.append(chain.begin(), chain.end());
                }
            }
        }
    }
    const bool fuses_everything
        = tm.Options.AllowFPOpFusion == llvm::FPOpFusion::Fast;
    for (llvm::BinaryOperator *addition : additions) {
        if (!fuses_everything) {
            addition->setHasAllowContract(false);
            continue;
        }
        for (llvm::Use &operand : addition->operands()) {
            if (is_product(operand.get())) {
                llvm::IRBuilder<> builder(addition);
                builder.setFastMathFlags(addition->getFastMathFlags());
                operand.set(builder.CreateArithmeticFence(operand.get(),
                    addition->getType()));
            }
        }
    }
#else
    (void)f;
    (void)tm;
#endif
}

/*
MAXVAL of a real array is a loop that updates the accumulator `r` with

    %c = fcmp nsz ogt double %x, %r
    %s = select i1 %c, double %x, double %r

The vectorizer accepts this only if there are no NaNs, since it cannot know
that `r` is never one: it starts from a number, and a NaN `x` never replaces
it. So the elements can be compared in any order, and `nsz`, which the code
generation sets in these loops only, tells that it does not matter which one
of several equal elements is the result. In this case `llvm.maximumnum`, which
ignores a NaN operand, is the same operation, and one that LLVM vectorizes.

On most targets it takes more instructions than the compare and select, because
either operand may be a NaN. So once the loops are vectorized, the intrinsic is
replaced by a compare and select again.
*/
bool use_extremum_intrinsics(const llvm::LoopInfo &loops) {
#if LLVM_VERSION_MAJOR >= 21
    llvm::SmallVector<std::pair<llvm::SelectInst*, llvm::Intrinsic::ID>, 4> updates;
    for (llvm::Loop *loop : loops.getLoopsInPreorder()) {
        llvm::BasicBlock *latch = loop->getLoopLatch();
        llvm::BasicBlock *preheader = loop->getLoopPreheader();
        if (!latch || !preheader) {
            continue;
        }
        for (llvm::PHINode &r : loop->getHeader()->phis()) {
            auto *init = llvm::dyn_cast<llvm::ConstantFP>(
                r.getIncomingValueForBlock(preheader));
            auto *update = llvm::dyn_cast<llvm::SelectInst>(
                r.getIncomingValueForBlock(latch));
            if (!init || init->isNaN() || !update || update->getFalseValue() != &r) {
                continue;
            }
            auto *compare = llvm::dyn_cast<llvm::FCmpInst>(update->getCondition());
            if (!compare || !compare->hasNoSignedZeros() ||
                    compare->getOperand(0) != update->getTrueValue() ||
                    compare->getOperand(1) != &r) {
                continue;
            }
            if (compare->getPredicate() == llvm::CmpInst::FCMP_OGT) {
                updates.push_back({update, llvm::Intrinsic::maximumnum});
            } else if (compare->getPredicate() == llvm::CmpInst::FCMP_OLT) {
                updates.push_back({update, llvm::Intrinsic::minimumnum});
            }
        }
    }
    for (auto &[update, intrinsic] : updates) {
        llvm::IRBuilder<> builder(update);
        llvm::FastMathFlags no_signed_zeros;
        no_signed_zeros.setNoSignedZeros();
        builder.setFastMathFlags(no_signed_zeros);
        update->replaceAllUsesWith(builder.CreateBinaryIntrinsic(intrinsic,
            update->getTrueValue(), update->getFalseValue()));
        auto *compare = llvm::cast<llvm::Instruction>(update->getCondition());
        update->eraseFromParent();
        if (compare->use_empty()) {
            // Another use of the accumulator would prevent the vectorization
            compare->eraseFromParent();
        }
    }
    return !updates.empty();
#else
    (void)loops;
    return false;
#endif
}

#if LLVM_VERSION_MAJOR >= 21
namespace {

bool is_extremum_intrinsic(const llvm::Value *v) {
    auto *call = llvm::dyn_cast<llvm::IntrinsicInst>(v);
    return call && call->hasNoSignedZeros() &&
        (call->getIntrinsicID() == llvm::Intrinsic::maximumnum ||
            call->getIntrinsicID() == llvm::Intrinsic::minimumnum);
}

bool is_extremum_of_elements(const llvm::Value *v) {
    auto *call = llvm::dyn_cast<llvm::IntrinsicInst>(v);
    return call && (call->getIntrinsicID() == llvm::Intrinsic::vector_reduce_fmax ||
        call->getIntrinsicID() == llvm::Intrinsic::vector_reduce_fmin);
}

// Whether `v` is not a NaN if none of the values in `assumed` is.
bool is_never_nan(llvm::Value *v, llvm::SmallPtrSetImpl<llvm::Value*> &assumed) {
    if (llvm::isa<llvm::PoisonValue>(v)) {
        return true;
    }
    if (auto *constant = llvm::dyn_cast<llvm::Constant>(v)) {
        auto *splat = llvm::dyn_cast_or_null<llvm::ConstantFP>(
            constant->getType()->isVectorTy() ? constant->getSplatValue() : constant);
        return splat && !splat->isNaN();
    }
    if (assumed.contains(v)) {
        return true;
    }
    if (auto *phi = llvm::dyn_cast<llvm::PHINode>(v)) {
        assumed.insert(phi);
        return llvm::all_of(phi->incoming_values(), [&](llvm::Value *incoming) {
            return is_never_nan(incoming, assumed);
        });
    }
    if (is_extremum_intrinsic(v)) {
        // A NaN operand is ignored. The accumulator is the second operand.
        return is_never_nan(llvm::cast<llvm::User>(v)->getOperand(1), assumed);
    }
    if (is_extremum_of_elements(v)) {
        return is_never_nan(llvm::cast<llvm::User>(v)->getOperand(0), assumed);
    }
    if (auto *extract = llvm::dyn_cast<llvm::ExtractElementInst>(v)) {
        return is_never_nan(extract->getVectorOperand(), assumed);
    }
    if (auto *shuffle = llvm::dyn_cast<llvm::ShuffleVectorInst>(v)) {
        return is_never_nan(shuffle->getOperand(0), assumed) &&
            is_never_nan(shuffle->getOperand(1), assumed);
    }
    if (auto *insert = llvm::dyn_cast<llvm::InsertElementInst>(v)) {
        return is_never_nan(insert->getOperand(0), assumed) &&
            is_never_nan(insert->getOperand(1), assumed);
    }
    return false;
}

} // namespace
#endif

void expand_extremum_intrinsics(llvm::Function &f) {
#if LLVM_VERSION_MAJOR >= 21
    llvm::SmallVector<llvm::IntrinsicInst*, 8> extrema;
    for (llvm::Instruction &i : llvm::instructions(f)) {
        llvm::SmallPtrSet<llvm::Value*, 8> assumed;
        if (is_extremum_intrinsic(&i) && is_never_nan(i.getOperand(1), assumed)) {
            extrema.push_back(llvm::cast<llvm::IntrinsicInst>(&i));
        } else if (is_extremum_of_elements(&i) && is_never_nan(i.getOperand(0), assumed)) {
            i.setHasNoNaNs(true);
        }
    }
    for (llvm::IntrinsicInst *extremum : extrema) {
        llvm::IRBuilder<> builder(extremum);
        llvm::Value *x = extremum->getOperand(0), *r = extremum->getOperand(1);
        bool is_max = extremum->getIntrinsicID() == llvm::Intrinsic::maximumnum;
        extremum->replaceAllUsesWith(builder.CreateSelect(builder.CreateFCmp(
            is_max ? llvm::CmpInst::FCMP_OGT : llvm::CmpInst::FCMP_OLT, x, r), x, r));
        extremum->eraseFromParent();
    }
#else
    (void)f;
#endif
}

} // namespace LCompilers
