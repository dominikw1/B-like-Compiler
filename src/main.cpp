#include "AssemblyPrinter/ASMPrinter.h"
#include "IRGenerator/SSAGeneration.h"
#include "InstructionSelector/InstructionSelector.h"
#include "Optimizer/Optimizer.h"
#include "Parser/AST.h"
#include "Parser/Parser.h"
#include "Parser/Scanner.h"
#include "RegisterAllocator/RegisterAllocator.h"
#include <fstream>
#include <sstream>
#include <stdexcept>
#include <string>

int main(int argc, char** argv) {
    if (argc != 2 && argc != 3) {
        std::cerr << "Usage: " << argv[0] << " [-c/-a/-l/-i/-r] <input>\n";
        return EXIT_FAILURE;
    }
    try {
        bool earlyAbort = (argc == 3);
        std::string_view flag = earlyAbort ? std::string_view{argv[1]} : std::string_view{};
        if (earlyAbort && flag != "-c" && flag != "-a" && flag != "-l" && flag != "-i" && flag != "-r") {
            std::cerr << "Unknown option: " << flag << "\n";
            std::cerr << "Usage: " << argv[0] << " [-c/-a/-l/-i/-r] <input>\n";
            return EXIT_FAILURE;
        }
        std::string inputPath{argv[earlyAbort ? 2 : 1]};
        std::ifstream input{inputPath};
        if (!input.is_open()) {
            std::cerr << "Failed to open input file: " << inputPath << "\n";
            return EXIT_FAILURE;
        }
        std::string program{std::istreambuf_iterator<char>(input), std::istreambuf_iterator<char>()};
        auto lexed{scan(program)};
        auto ast{parse(lexed)};

        if (earlyAbort && flag == "-c") {
            // only AST build and sema
            return EXIT_SUCCESS;
        }

        if (earlyAbort && flag == "-a") {
            std::cout << ast.sExpression() << "\n";
            return EXIT_SUCCESS;
        }

        auto IR = generateIR(std::move(ast));
        optimize(IR.module.get());

        if (earlyAbort && flag == "-l") {
            IR.module->print(llvm::outs(), nullptr);
            return EXIT_SUCCESS;
        }

        auto normalFunctions = doInstructionSelection(*IR.module);
        if (earlyAbort && flag == "-i") {
            IR.module->print(llvm::outs(), nullptr);
            return EXIT_SUCCESS;
        }

        allocateRegisters(*IR.module, normalFunctions);
        if (earlyAbort && flag == "-r") {
            IR.module->print(llvm::outs(), nullptr);
            return EXIT_SUCCESS;
        }

        auto assembly = turnToASM(*IR.module);
        llvm::outs() << assembly << "\n";
        return EXIT_SUCCESS;
    } catch (std::exception& e) {
        std::cerr << e.what() << "\n";
        return EXIT_FAILURE;
    }
}