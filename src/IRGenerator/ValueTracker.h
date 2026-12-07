#pragma once
#include "llvm/IR/IRBuilder.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/Value.h"
#include <cstdint>
#include <unordered_map>
#include <unordered_set>
#include <utility>
#include <vector>

class ValueTracker {
  public:
    using VarId = std::uint64_t;

  private:
    std::unordered_map<VarId, std::unordered_map<const llvm::BasicBlock*, llvm::Value*>> currentDef;
    std::unordered_map<llvm::Value*, std::vector<std::pair<const llvm::BasicBlock*, VarId>>> valueToLocation;

    std::unordered_set<const llvm::BasicBlock*> sealed;
    std::unordered_map<const llvm::BasicBlock*, std::unordered_map<VarId, llvm::Value*>> incompletePhis;

    llvm::LLVMContext& context;
    llvm::IRBuilder<> builder;

    llvm::Value* reduceTrivialPhi(llvm::PHINode* phi);
    llvm::Value* castToType(llvm::Value* val, llvm::Type* type);
    llvm::Value* addPhiOperands(VarId var, llvm::PHINode* phi, llvm::BasicBlock* block);
    llvm::Value* readVariableRecursive(VarId var, bool isAlloca, llvm::BasicBlock* block);

  public:
    ValueTracker(llvm::LLVMContext& context) : context{context}, builder{context} {}

    void reset();
    void sealBlock(llvm::BasicBlock* block);
    llvm::Value* readVariable(VarId var, bool isAlloca, llvm::BasicBlock* block);
    void writeVariable(VarId var, const llvm::BasicBlock* block, llvm::Value* value);
};