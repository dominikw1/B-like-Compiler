#include "ValueTracker.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/Type.h"
#include "llvm/IR/ValueHandle.h"
#include "llvm/Transforms/Utils/BasicBlockUtils.h"

void ValueTracker::reset() {
    currentDef.clear();
    valueToLocation.clear();
    sealed.clear();
    incompletePhis.clear();
}

void ValueTracker::writeVariable(VarId var, const llvm::BasicBlock* block, llvm::Value* value) {
    currentDef[var][block] = value;
    valueToLocation[value].emplace_back(block, var);
}

llvm::Value* ValueTracker::reduceTrivialPhi(llvm::PHINode* phi) {
    llvm::Value* uniqueVal = phi->hasConstantValue();
    if (!uniqueVal) {
        return phi;
    }

    std::vector<llvm::WeakVH> users;
    for (auto* user : phi->users()) {
        if (user != phi && llvm::isa<llvm::PHINode>(user)) {
            users.emplace_back(user);
        }
    }

    if (auto it = valueToLocation.find(phi); it != valueToLocation.end()) {
        auto locations = std::move(it->second);
        valueToLocation.erase(it);
        for (const auto& [block, varId] : locations) {
            if (currentDef[varId][block] == phi) {
                currentDef[varId][block] = uniqueVal;
                valueToLocation[uniqueVal].emplace_back(block, varId);
            }
        }
    }

    auto phiIt = phi->getIterator();
    llvm::ReplaceInstWithValue(phiIt, uniqueVal);

    for (auto& userVH : users) {
        if (auto* userPhi = llvm::dyn_cast_or_null<llvm::PHINode>(static_cast<llvm::Value*>(userVH))) {
            reduceTrivialPhi(userPhi);
        }
    }

    return uniqueVal;
}

llvm::Value* ValueTracker::castToType(llvm::Value* val, llvm::Type* type) {
    if (val->getType() == type) {
        return val;
    }
    if (auto* constInt = llvm::dyn_cast<llvm::ConstantInt>(val)) {
        if (type->isPointerTy()) {
            return llvm::ConstantExpr::getIntToPtr(constInt, type);
        }
        if (type->isIntegerTy()) {
            if (constInt->getType()->isIntegerTy(1)) {
                return llvm::ConstantInt::get(type, constInt->getZExtValue());
            }
            return llvm::ConstantInt::get(type, constInt->getSExtValue(), true);
        }
    }
    if (auto* constVal = llvm::dyn_cast<llvm::Constant>(val)) {
        if (type->isIntegerTy() && constVal->getType()->isPointerTy()) {
            return llvm::ConstantExpr::getPtrToInt(constVal, type);
        }
        if (type->isPointerTy() && constVal->getType()->isIntegerTy()) {
            return llvm::ConstantExpr::getIntToPtr(constVal, type);
        }
    }

    if (llvm::isa<llvm::PHINode>(val)) {
        builder.SetInsertPoint(llvm::cast<llvm::Instruction>(val)->getParent()->getFirstInsertionPt());
    } else if (auto* param = llvm::dyn_cast<llvm::Argument>(val)) {
        builder.SetInsertPoint(param->getParent()->getEntryBlock().getFirstInsertionPt());
    } else {
        builder.SetInsertPoint(llvm::cast<llvm::Instruction>(val)->getNextNode());
    }
    if (type->isIntegerTy() && val->getType()->isPointerTy()) {
        return builder.CreatePtrToInt(val, type);
    }
    if (type->isPointerTy() && val->getType()->isIntegerTy()) {
        return builder.CreateIntToPtr(val, type);
    }
    if (type->isIntegerTy() && val->getType()->isIntegerTy(1)) {
        return builder.CreateZExt(val, type);
    }
    return builder.CreateSExtOrTrunc(val, type);
}

llvm::Value* ValueTracker::addPhiOperands(VarId var, llvm::PHINode* phi, llvm::BasicBlock* block) {
    for (auto* pred : llvm::predecessors(block)) {
        auto* newV = readVariable(var, phi->getType()->isPointerTy(), pred);
        if (newV->getType() != phi->getType()) {
            newV = castToType(newV, phi->getType());
        }
        phi->addIncoming(newV, pred);
    }
    return reduceTrivialPhi(phi);
}

void ValueTracker::sealBlock(llvm::BasicBlock* block) {
    if (sealed.contains(block)) {
        return;
    }
    while (true) {
        auto it = incompletePhis.find(block);
        if (it == incompletePhis.end() || it->second.empty()) {
            break;
        }
        std::vector<std::pair<VarId, llvm::WeakVH>> phis;
        phis.reserve(it->second.size());
        for (auto& [varId, val] : it->second) {
            phis.emplace_back(varId, val);
        }
        incompletePhis.erase(it);
        for (auto& [varId, vh] : phis) {
            if (auto* phi = llvm::dyn_cast_or_null<llvm::PHINode>(static_cast<llvm::Value*>(vh))) {
                addPhiOperands(varId, phi, block);
            }
        }
    }
    sealed.insert(block);
}

llvm::Value* ValueTracker::readVariableRecursive(VarId var, bool isAlloca, llvm::BasicBlock* block) {
    llvm::Value* val{};
    if (!sealed.contains(block)) {
        // Incomplete CFG
        val = llvm::PHINode::Create(isAlloca ? static_cast<llvm::Type*>(llvm::PointerType::get(context, 0))
                                             : llvm::Type::getInt64Ty(context),
                                    0, "incompletePhi");
        auto* insertPlace = block->getFirstNonPHI();
        if (insertPlace) {
            llvm::cast<llvm::Instruction>(val)->insertBefore(insertPlace);
        } else {
            builder.SetInsertPoint(block);
            builder.Insert(val);
        }
        incompletePhis[block][var] = val;
        writeVariable(var, block, val);
    } else if (llvm::pred_size(block) == 1) {
        // Optimize the common case of one predecessor : No phi needed
        val = readVariable(var, isAlloca, *llvm::pred_begin(block));
        writeVariable(var, block, val);
    } else {
        auto* phi = llvm::PHINode::Create(isAlloca ? static_cast<llvm::Type*>(llvm::PointerType::get(context, 0))
                                                   : llvm::Type::getInt64Ty(context),
                                          llvm::pred_size(block));
        auto* insertPlace = block->getFirstNonPHI();
        if (insertPlace) {
            phi->insertBefore(insertPlace);
        } else {
            builder.SetInsertPoint(block);
            builder.Insert(phi);
        }
        writeVariable(var, block, phi);
        addPhiOperands(var, phi, block);
        val = currentDef[var][block];
    }
    return val;
}

llvm::Value* ValueTracker::readVariable(VarId var, bool isAlloca, llvm::BasicBlock* block) {
    if (auto varIt = currentDef.find(var); varIt != currentDef.end()) {
        if (auto blockIt = varIt->second.find(block); blockIt != varIt->second.end()) {
            return blockIt->second;
        }
    }
    return readVariableRecursive(var, isAlloca, block);
}
