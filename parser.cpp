#include <algorithm>
#include <cctype>
#include <cstdint>
#include <deque>
#include <fstream>
#include <iostream>
#include <map>
#include <stdexcept>
#include <string>
#include <unordered_map>
#include <variant>

using namespace std;

using Opcode = uint8_t;
constexpr Opcode OPC_3 = 0b0000011;
constexpr Opcode OPC_15 = 0b0001111;
constexpr Opcode OPC_19 = 0b0010011;
constexpr Opcode OPC_23 = 0b0010111;
constexpr Opcode OPC_35 = 0b0100011;
constexpr Opcode OPC_51 = 0b0110011;
constexpr Opcode OPC_55 = 0b0110111;
constexpr Opcode OPC_99 = 0b1100011;
constexpr Opcode OPC_103 = 0b1100111;
constexpr Opcode OPC_111 = 0b1101111;
constexpr Opcode OPC_115 = 0b1110011;

using Funct3 = uint8_t;
constexpr Funct3 F0 = 0b000;
constexpr Funct3 F1 = 0b001;
constexpr Funct3 F2 = 0b010;
constexpr Funct3 F3 = 0b011;
constexpr Funct3 F4 = 0b100;
constexpr Funct3 F5 = 0b101;
constexpr Funct3 F6 = 0b110;
constexpr Funct3 F7 = 0b111;

using Funct7 = uint8_t;
constexpr Funct7 F0_7 = 0b0000000;
constexpr Funct7 F1_7 = 0b0000001;
constexpr Funct7 F32_7 = 0b0100000;

struct R_Type {
    uint8_t rd;
    Funct3 funct3;
    uint8_t rs1;
    uint8_t rs2;
    Funct7 funct7;
};

struct I_Type {
    uint8_t rd;
    Funct3 funct3;
    uint8_t rs1;
    int32_t imm;
};

struct S_Type {
    Funct3 funct3;
    uint8_t rs1;
    uint8_t rs2;
    int32_t imm;
};

struct B_Type {
    Funct3 funct3;
    uint8_t rs1;
    uint8_t rs2;
    int32_t imm;
};

struct U_Type {
    uint8_t rd;
    int32_t imm;
};

struct J_Type {
    uint8_t rd;
    int32_t imm;
};

struct Fence_Type {
    uint8_t pred;
    uint8_t succ;
};

struct System_Type {
    string sys_call;

    explicit System_Type(string str) { sys_call = str; }
};


struct Instruction {
    string name;
    string type_name;
    Opcode opcode;
    variant<R_Type, I_Type, S_Type, B_Type, U_Type, J_Type, Fence_Type, System_Type> type;

    Instruction(string name, Opcode opcode, R_Type r) {
        this->name = name, this->opcode = opcode, this->type = r, this->type_name = "R_type";
    }

    Instruction(string name, Opcode opcode, I_Type i) {
        this->name = name, this->opcode = opcode, this->type = i, this->type_name = "I_type";
    }

    Instruction(string name, Opcode opcode, S_Type s) {
        this->name = name, this->opcode = opcode, this->type = s, this->type_name = "S_type";
    }

    Instruction(string name, Opcode opcode, B_Type b) {
        this->name = name, this->opcode = opcode, this->type = b, this->type_name = "B_type";
    }

    Instruction(string name, Opcode opcode, U_Type u) {
        this->name = name, this->opcode = opcode, this->type = u, this->type_name = "U_type";
    }

    Instruction(string name, Opcode opcode, J_Type j) {
        this->name = name, this->opcode = opcode, this->type = j, this->type_name = "J_type";
    }

    Instruction(string name, Opcode opcode, Fence_Type fence) {
        this->name = name, this->opcode = opcode, this->type = fence, this->type_name = "Fence_type";
    }

    Instruction(string name, Opcode opcode, System_Type system) {
        this->name = name, this->opcode = opcode, this->type = system, this->type_name = "System_type";
    }
};


map<string, int> registers = {{"zero", 0}, {"ra", 1},   {"sp", 2},   {"gp", 3},   {"tp", 4},   {"t0", 5},   {"t1", 6},
                              {"t2", 7},   {"s0", 8},   {"fp", 8},   {"s1", 9},   {"a0", 10},  {"a1", 11},  {"a2", 12},
                              {"a3", 13},  {"a4", 14},  {"a5", 15},  {"a6", 16},  {"a7", 17},  {"s2", 18},  {"s3", 19},
                              {"s4", 20},  {"s5", 21},  {"s6", 22},  {"s7", 23},  {"s8", 24},  {"s9", 25},  {"s10", 26},
                              {"s11", 27}, {"t3", 28},  {"t4", 29},  {"t5", 30},  {"t6", 31}};

struct Parser {
    string filename;

    explicit Parser(string filename) { this->filename = filename; }

    static int get_register(string reg) {
        if (reg.size() >= 2 && (reg[0] == 'x' || reg[0] == 'r')) {
            string digits = reg.substr(1);
            if (digits.find_first_not_of("0123456789") == string::npos) {
                try {
                    int number = stoi(digits);
                    if (number <= 31) return number;
                } catch (const exception &) {}
            }
        }
        auto found = registers.find(reg);
        if (found != registers.end()) return found->second;
        throw invalid_argument("неизвестный регистр '" + reg + "'");
    }

    static int parse_imm(string immStr) {
        try {
            size_t prefix = (immStr.size() > 0 && (immStr[0] == '-' || immStr[0] == '+')) ? 1 : 0;
            bool hexadecimal = immStr.size() > prefix + 2 && immStr[prefix] == '0' &&
                               (immStr[prefix + 1] == 'x' || immStr[prefix + 1] == 'X');
            size_t end = 0;
            long long value = stoll(immStr, &end, hexadecimal ? 16 : 10);
            if (end == immStr.size() && value >= INT32_MIN && value <= INT32_MAX)
                return static_cast<int32_t>(value);
        } catch (const exception &) {}
        throw invalid_argument("некорректное число '" + immStr + "'");
    }

    static uint8_t makeArg(string str) {
        bool isNum = !str.empty();
        for (size_t i = 0; i < str.size(); i++) {
            if (str[i] > '9' || str[i] < '0') {
                isNum = false;
            }
        }
        if (isNum) {
            int value = parse_imm(str);
            if (value < 0 || value > 15) throw invalid_argument("аргумент fence должен быть от 0 до 15");
            return static_cast<uint8_t>(value);
        } else {
            uint8_t ans = 0;
            for (char chr: str) {
                if (chr == 'w') {
                    ans |= 1;
                }
                if (chr == 'r') {
                    ans |= 2;
                }
                if (chr == 'o') {
                    ans |= 4;
                }
                if (chr == 'i') {
                    ans |= 8;
                }
                if (chr != 'w' && chr != 'r' && chr != 'o' && chr != 'i')
                    throw invalid_argument("некорректный аргумент fence '" + str + "'");
            }
            return ans;
        }
    }

    static Instruction makeInstruction(string command, deque<string> details) {
        size_t expected = 0;
        if (command == "add" || command == "sub" || command == "sll" || command == "slt" || command == "sltu" ||
            command == "xor" || command == "srl" || command == "sra" || command == "or" || command == "and" ||
            command == "mul" || command == "mulh" || command == "mulhsu" || command == "mulhu" || command == "div" ||
            command == "divu" || command == "rem" || command == "remu" || command == "addi" || command == "slti" ||
            command == "sltiu" || command == "xori" || command == "ori" || command == "andi" || command == "slli" ||
            command == "srli" || command == "srai" || command == "beq" || command == "bne" || command == "blt" ||
            command == "bge" || command == "bltu" || command == "bgeu" || command == "lb" || command == "lh" ||
            command == "lw" || command == "lbu" || command == "lhu" || command == "jalr" || command == "sb" ||
            command == "sh" || command == "sw") expected = 3;
        else if (command == "jal" || command == "lui" || command == "auipc" || command == "fence") expected = 2;
        else if (command == "ecall" || command == "ebreak" || command == "pause" || command == "fence.tso" || command == "nop") expected = 0;
        else throw invalid_argument("неизвестная инструкция '" + command + "'");
        if (details.size() != expected && !(command == "fence" && details.empty()))
            throw invalid_argument("инструкция '" + command + "': ожидается " + to_string(expected) +
                                   " операнд(а), получено " + to_string(details.size()));

        if (command == "beq" || command == "bne" || command == "blt" || command == "bge" ||
            command == "bltu" || command == "bgeu" || command == "jal") {
            int imm = parse_imm(details.back());
            int min = command == "jal" ? -1048576 : -4096;
            int max = command == "jal" ? 1048574 : 4094;
            if (imm < min || imm > max || imm % 2 != 0)
                throw invalid_argument("смещение перехода вне диапазона или не кратно 2");
        } else if (command == "slli" || command == "srli" || command == "srai") {
            int imm = parse_imm(details.back());
            if (imm < 0 || imm > 31) throw invalid_argument("величина сдвига должна быть от 0 до 31");
        } else if (expected == 3 && command != "add" && command != "sub" && command != "sll" &&
                   command != "slt" && command != "sltu" && command != "xor" && command != "srl" &&
                   command != "sra" && command != "or" && command != "and" && command != "mul" &&
                   command != "mulh" && command != "mulhsu" && command != "mulhu" && command != "div" &&
                   command != "divu" && command != "rem" && command != "remu") {
            int imm = parse_imm(command == "lb" || command == "lh" || command == "lw" ||
                                command == "lbu" || command == "lhu" || command == "sb" ||
                                command == "sh" || command == "sw" ? details[1] : details[2]);
            if (imm < -2048 || imm > 2047)
                throw invalid_argument("непосредственное значение должно быть от -2048 до 2047");
        } else if (command == "lui" || command == "auipc") {
            int imm = parse_imm(details[1]);
            if (imm < -524288 || imm > 1048575)
                throw invalid_argument("значение U-типа должно помещаться в 20 бит");
        }
        if (command == "add" || command == "sub" || command == "sll" || command == "slt" || command == "sltu" ||
            command == "xor" || command == "srl" || command == "sra" || command == "or" || command == "and" ||
            command == "mul" || command == "mulh" || command == "mulhsu" || command == "mulhu" || command == "div" ||
            command == "divu" || command == "rem" || command == "remu") {
            return makeOP(command, details);
        }
        if (command == "addi" || command == "slti" || command == "sltiu" || command == "xori" || command == "ori" ||
            command == "andi" || command == "slli" || command == "srli" || command == "srai") {
            return makeOP_IMM(command, details);
        }
        if (command == "beq" || command == "bne" || command == "blt" || command == "bge" || command == "bltu" ||
            command == "bgeu") {
            return makeBRANCH(command, details);
        }
        if (command == "lb" || command == "lh" || command == "lw" || command == "lbu" || command == "lhu") {
            return makeLOAD(command, details);
        }
        if (command == "jal") {
            return makeJAL(command, details);
        }
        if (command == "jalr") {
            return makeJALR(command, details);
        }
        if (command == "sb" || command == "sh" || command == "sw") {
            return makeSTORE(command, details);
        }
        if (command == "lui") {
            return makeLUI(command, details);
        }
        if (command == "auipc") {
            return makeAUIPC(command, details);
        }
        if (command == "fence") {
            return makeFENCE(command, details);
        }
        if (command == "ecall" || command == "ebreak" || command == "pause" || command == "fence.tso" ||
            command == "nop") {
            return makeSYSTEM(command);
        }
        throw invalid_argument("неизвестная инструкция '" + command + "'");
    }


    static Instruction makeOP(string command, deque<string> details) {
        uint8_t rd = static_cast<uint8_t>(get_register(details[0]));
        uint8_t rs1 = static_cast<uint8_t>(get_register(details[1]));
        uint8_t rs2 = static_cast<uint8_t>(get_register(details[2]));
        Funct3 f3;
        Funct7 f7;

        if (command == "add") {
            f3 = F0;
            f7 = F0_7;
        }
        if (command == "sub") {
            f3 = F0;
            f7 = F32_7;
        }
        if (command == "sll") {
            f3 = F1;
            f7 = F0_7;
        }
        if (command == "slt") {
            f3 = F2;
            f7 = F0_7;
        }
        if (command == "sltu") {
            f3 = F3;
            f7 = F0_7;
        }
        if (command == "xor") {
            f3 = F4;
            f7 = F0_7;
        }
        if (command == "srl") {
            f3 = F5;
            f7 = F0_7;
        }
        if (command == "sra") {
            f3 = F5;
            f7 = F32_7;
        }
        if (command == "or") {
            f3 = F6;
            f7 = F0_7;
        }
        if (command == "and") {
            f3 = F7;
            f7 = F0_7;
        }
        if (command == "mul") {
            f3 = F0;
            f7 = F1_7;
        }
        if (command == "mulh") {
            f3 = F1;
            f7 = F1_7;
        }
        if (command == "mulhsu") {
            f3 = F2;
            f7 = F1_7;
        }
        if (command == "mulhu") {
            f3 = F3;
            f7 = F1_7;
        }
        if (command == "div") {
            f3 = F4;
            f7 = F1_7;
        }
        if (command == "divu") {
            f3 = F5;
            f7 = F1_7;
        }
        if (command == "rem") {
            f3 = F6;
            f7 = F1_7;
        }
        if (command == "remu") {
            f3 = F7;
            f7 = F1_7;
        }
        R_Type r{rd, f3, rs1, rs2, f7};
        return Instruction(command, OPC_51, r);
    }

    static Instruction makeOP_IMM(string command, deque<string> details) {
        uint8_t rd = static_cast<uint8_t>(get_register(details[0]));
        uint8_t rs1 = static_cast<uint8_t>(get_register(details[1]));
        int32_t imm = parse_imm(details[2]);
        Funct3 f3;

        if (command == "addi") {
            f3 = F0;
        }
        if (command == "slti") {
            f3 = F2;
        }
        if (command == "sltiu") {
            f3 = F3;
        }
        if (command == "xori") {
            f3 = F4;
        }
        if (command == "ori") {
            f3 = F6;
        }
        if (command == "andi") {
            f3 = F7;
        }
        if (command == "slli") {
            f3 = F1;
        }
        if (command == "srli") {
            f3 = F5;
        }
        if (command == "srai") {
            f3 = F5;
            imm += 1024;
        }
        I_Type i = {rd, f3, rs1, imm};
        return Instruction(command, OPC_19, i);
    }

    static Instruction makeBRANCH(string command, deque<string> details) {
        uint8_t rs1 = static_cast<uint8_t>(get_register(details[0]));
        uint8_t rs2 = static_cast<uint8_t>(get_register(details[1]));
        int32_t imm = parse_imm(details[2]);
        Funct3 f3;

        if (command == "beq") {
            f3 = F0;
        }
        if (command == "bne") {
            f3 = F1;
        }
        if (command == "blt") {
            f3 = F4;
        }
        if (command == "bge") {
            f3 = F5;
        }
        if (command == "bltu") {
            f3 = F6;
        }
        if (command == "bgeu") {
            f3 = F7;
        }
        B_Type b = {f3, rs1, rs2, imm};
        return Instruction(command, OPC_99, b);
    }

    static Instruction makeLOAD(string command, deque<string> details) {
        uint8_t rd = static_cast<uint8_t>(get_register(details[0]));
        int32_t imm = parse_imm(details[1]);
        uint8_t rs1 = static_cast<uint8_t>(get_register(details[2]));
        Funct3 f3;

        if (command == "lb") {
            f3 = F0;
        }
        if (command == "lh") {
            f3 = F1;
        }
        if (command == "lw") {
            f3 = F2;
        }
        if (command == "lbu") {
            f3 = F4;
        }
        if (command == "lhu") {
            f3 = F5;
        }
        I_Type i = {rd, f3, rs1, imm};
        return Instruction(command, OPC_3, i);
    }

    static Instruction makeSTORE(string command, deque<string> details) {
        uint8_t rs2 = static_cast<uint8_t>(get_register(details[0]));
        int32_t imm = parse_imm(details[1]);
        uint8_t rs1 = static_cast<uint8_t>(get_register(details[2]));
        Funct3 f3;

        if (command == "sb") {
            f3 = F0;
        }
        if (command == "sh") {
            f3 = F1;
        }
        if (command == "sw") {
            f3 = F2;
        }
        S_Type s{f3, rs1, rs2, imm};
        return Instruction(command, OPC_35, s);
    }

    static Instruction makeLUI(string command, deque<string> details) {
        uint8_t rd = static_cast<uint8_t>(get_register(details[0]));
        int32_t imm = parse_imm(details[1]);
        U_Type u = {rd, imm};
        return Instruction(command, OPC_55, u);
    }

    static Instruction makeAUIPC(string command, deque<string> details) {
        uint8_t rd = static_cast<uint8_t>(get_register(details[0]));
        int32_t imm = parse_imm(details[1]);
        U_Type u = {rd, imm};
        return Instruction(command, OPC_23, u);
    }

    static Instruction makeJAL(string command, deque<string> details) {
        uint8_t rd = static_cast<uint8_t>(get_register(details[0]));
        int32_t imm = parse_imm(details[1]);
        J_Type j = {rd, imm};
        return Instruction(command, OPC_111, j);
    }

    static Instruction makeJALR(string command, deque<string> details) {
        uint8_t rd = static_cast<uint8_t>(get_register(details[0]));
        uint8_t rs1 = static_cast<uint8_t>(get_register(details[1]));
        int32_t imm = parse_imm(details[2]);
        I_Type it = {rd, F0, rs1, imm};
        return Instruction(command, OPC_103, it);
    }

    static Instruction makeFENCE(string command, deque<string> details) {
        if (details.empty()) return Instruction(command, OPC_15, Fence_Type{15, 15});
        uint8_t pred_val = makeArg(details[0]);
        uint8_t succ_val = makeArg(details[1]);
        Fence_Type ft{pred_val, succ_val};
        return Instruction(command, OPC_15, ft);
    }

    static Instruction makeSYSTEM(string command) {
        System_Type sys_type(command);
        return Instruction(command, command == "ecall" || command == "ebreak" ? OPC_115 : OPC_15, sys_type);
    }

    deque<Instruction> parse() {
        ifstream in(filename);
        if (!in) throw runtime_error("не удалось открыть файл '" + filename + "'");
        string str;
        deque<Instruction> instructions;
        size_t line_number = 0;
        while (getline(in, str)) {
            ++line_number;
            size_t comment = str.find('#');
            size_t slash_comment = str.find("//");
            size_t semicolon_comment = str.find(';');
            if (slash_comment != string::npos) comment = min(comment, slash_comment);
            if (semicolon_comment != string::npos) comment = min(comment, semicolon_comment);
            if (comment != string::npos) str.resize(comment);
            deque<string> arguments;
            string token;
            for (char c: str) {
                if (isspace(static_cast<unsigned char>(c)) || c == ',' || c == '(' || c == ')') {
                    if (!token.empty()) {
                        arguments.push_back(token);
                        token.clear();
                    }
                } else {
                    token.push_back(c);
                }
            }
            if (!token.empty()) arguments.push_back(token);
            if (arguments.empty()) continue;
            string command = arguments.front();
            arguments.pop_front();
            if (command == "jalr" && str.find('(') != string::npos && arguments.size() == 3)
                swap(arguments[1], arguments[2]);
            try {
                instructions.push_back(makeInstruction(command, arguments));
            } catch (const exception &e) {
                throw runtime_error("строка " + to_string(line_number) + ": " + e.what());
            }
        }
        if (!in.eof()) throw runtime_error("ошибка чтения файла '" + filename + "'");
        return instructions;
    }
};


struct CPU {
    uint32_t progCount = 0;
    deque<uint32_t> registers;
    unordered_map<uint32_t, uint8_t> memory;

    uint32_t load(uint32_t address, int bytes) const {
        uint32_t value = 0;
        for (int i = 0; i < bytes; ++i) {
            auto found = memory.find(address + static_cast<uint32_t>(i));
            if (found != memory.end()) value |= static_cast<uint32_t>(found->second) << (8 * i);
        }
        return value;
    }

    void store(uint32_t address, uint32_t value, int bytes) {
        for (int i = 0; i < bytes; ++i)
            memory[address + static_cast<uint32_t>(i)] = static_cast<uint8_t>(value >> (8 * i));
    }


    explicit CPU() {
        registers.resize(32);
        fill(registers.begin(), registers.end(), 0);
    }


    void runCommand(const Instruction &instr) {

        Opcode opcode = instr.opcode;

        auto type = instr.type;

        switch (opcode) {
            case OPC_3: {
                I_Type i = get<I_Type>(type);
                uint32_t address = registers[i.rs1] + static_cast<uint32_t>(i.imm);
                int bytes = i.funct3 == F0 || i.funct3 == F4 ? 1 : i.funct3 == F1 || i.funct3 == F5 ? 2 : 4;
                uint32_t value = load(address, bytes);
                if (i.funct3 == F0) value = static_cast<uint32_t>(static_cast<int32_t>(static_cast<int8_t>(value)));
                if (i.funct3 == F1) value = static_cast<uint32_t>(static_cast<int32_t>(static_cast<int16_t>(value)));
                if (i.rd != 0) {
                    registers[i.rd] = value;
                }
                progCount += 4;
                break;
            }

            case OPC_19: {
                I_Type i = get<I_Type>(type);
                int32_t rs1_value = static_cast<int32_t>(registers[i.rs1]);

                switch (i.funct3) {
                    case F0: // ADDI
                    {
                        if (i.rd != 0) {
                            registers[i.rd] = registers[i.rs1] + static_cast<uint32_t>(i.imm);
                        }
                        break;
                    }

                    case F2: // SLTI
                    {
                        if (i.rd != 0) {
                            registers[i.rd] = (rs1_value < i.imm) ? 1U : 0U;
                        }
                        break;
                    }

                    case F3: // SLTIU
                    {
                        if (i.rd != 0) {
                            registers[i.rd] =
                                    (static_cast<uint32_t>(registers[i.rs1]) < static_cast<uint32_t>(i.imm)) ? 1U : 0U;
                        }
                        break;
                    }

                    case F4: // XORI
                    {
                        if (i.rd != 0) {
                            registers[i.rd] = registers[i.rs1] ^ static_cast<uint32_t>(i.imm);
                        }
                        break;
                    }

                    case F6: // ORI
                    {
                        if (i.rd != 0) {
                            registers[i.rd] = registers[i.rs1] | static_cast<uint32_t>(i.imm);
                        }
                        break;
                    }

                    case F7: // ANDI
                    {
                        if (i.rd != 0) {
                            registers[i.rd] = registers[i.rs1] & static_cast<uint32_t>(i.imm);
                        }
                        break;
                    }

                    case F1: // SLLI
                    {
                        uint32_t shift = static_cast<uint32_t>((i.imm & 31));
                        uint32_t funct7 = static_cast<uint32_t>(((i.imm >> 5) & 127));

                        if (funct7 == 0) {
                            if (i.rd != 0) {
                                registers[i.rd] = registers[i.rs1] << shift;
                            }
                        }
                        break;
                    }

                    case F5: {
                        uint32_t shift = static_cast<uint32_t>((i.imm & 31));
                        uint32_t funct7 = static_cast<uint32_t>(((i.imm >> 5) & 127));

                        if (funct7 == 0) {
                            // SRLI
                            if (i.rd != 0) {
                                registers[i.rd] = registers[i.rs1] >> shift;
                            }
                        } else if (funct7 == 32) {
                            // SRAI
                            if (i.rd != 0) {
                                int32_t val = static_cast<int32_t>(registers[i.rs1]);
                                registers[i.rd] = static_cast<uint32_t>((val >> static_cast<int32_t>(shift)));
                            }
                        }
                        break;
                    }
                }
                progCount += 4;
                break;
            }

            case OPC_23: // AUIPC
            {
                U_Type u = get<U_Type>(type);
                if (u.rd != 0) {
                    registers[u.rd] = progCount + (static_cast<uint32_t>(u.imm) << 12);
                }
                progCount += 4;
                break;
            }
            case OPC_35: {
                S_Type s = get<S_Type>(type);
                uint32_t address = registers[s.rs1] + static_cast<uint32_t>(s.imm);
                store(address, registers[s.rs2], s.funct3 == F0 ? 1 : s.funct3 == F1 ? 2 : 4);
                progCount += 4;
                break;
            }
            case OPC_51: {
                R_Type r = get<R_Type>(type);
                int32_t srs1 = static_cast<int32_t>(registers[r.rs1]);
                int32_t srs2 = static_cast<int32_t>(registers[r.rs2]);

                switch (r.funct3) {
                    case F0: {
                        switch (r.funct7) {
                            case F0_7: // ADD
                            {
                                if (r.rd != 0) {
                                    registers[r.rd] = registers[r.rs1] + registers[r.rs2];
                                }
                                break;
                            }

                            case F32_7: // SUB
                            {
                                if (r.rd != 0) {
                                    registers[r.rd] = registers[r.rs1] - registers[r.rs2];
                                }
                                break;
                            }

                            case F1_7: // MUL
                            {
                                if (r.rd != 0) {
                                    int64_t prod = static_cast<int64_t>(srs1) * static_cast<int64_t>(srs2);
                                    registers[r.rd] = static_cast<uint32_t>(prod);
                                }
                                break;
                            }
                        }

                        break;
                    }

                    case F1:
                        switch (r.funct7) {
                            case F0_7: // SLL
                            {
                                if (r.rd != 0) {
                                    uint32_t shift = registers[r.rs2] & 31;
                                    registers[r.rd] = registers[r.rs1] << shift;
                                }
                                break;
                            }
                            case F1_7: // MULH
                            {
                                if (r.rd != 0) {
                                    int64_t prod = static_cast<int64_t>(srs1) * static_cast<int64_t>(srs2);
                                    registers[r.rd] = static_cast<uint32_t>((prod >> 32));
                                }
                                break;
                            }
                        }
                        break;

                    case F2: {
                        switch (r.funct7) {
                            case F0_7: // SLT
                            {
                                if (r.rd != 0) {
                                    registers[r.rd] = (srs1 < srs2) ? 1U : 0U;
                                }
                                break;
                            }

                            case F1_7: // MULHSU
                            {
                                if (r.rd != 0) {
                                    uint64_t big = static_cast<uint64_t>(static_cast<int64_t>(srs1) *
                                                                         static_cast<int64_t>(registers[r.rs2]));
                                    uint64_t write = static_cast<uint64_t>(big >> 32);
                                    registers[r.rd] = static_cast<uint32_t>(write);
                                }
                                break;
                            }
                        }
                        break;
                    }

                    case F3: {
                        switch (r.funct7) {
                            case F0_7: // SLTU
                            {
                                if (r.rd != 0) {
                                    registers[r.rd] = (static_cast<uint32_t>(registers[r.rs1]) <
                                                       static_cast<uint32_t>(registers[r.rs2]))
                                                              ? 1U
                                                              : 0U;
                                }
                                break;
                            }

                            case F1_7: // MULHU
                            {
                                if (r.rd != 0) {
                                    uint64_t big = static_cast<uint64_t>(registers[r.rs1]) *
                                                   static_cast<uint64_t>(registers[r.rs2]);
                                    uint64_t write = static_cast<uint64_t>(big >> 32);
                                    registers[r.rd] = static_cast<uint32_t>(write);
                                }
                                break;
                            }
                        }

                        break;
                    }

                    case F4: {
                        switch (r.funct7) {
                            case F0_7: // XOR
                            {
                                if (r.rd != 0) {
                                    registers[r.rd] = registers[r.rs1] ^ registers[r.rs2];
                                }

                                break;
                            }
                            case F1_7: // DIV
                            {
                                if (r.rd != 0) {
                                    if (registers[r.rs2] != 0) {
                                        registers[r.rd] = srs1 == INT32_MIN && srs2 == -1
                                                                  ? static_cast<uint32_t>(INT32_MIN)
                                                                  : static_cast<uint32_t>(srs1 / srs2);
                                    } else {
                                        registers[r.rd] = 4294967295U;
                                    }
                                }
                                break;
                            }
                        }
                        break;
                    }

                    case F5: {
                        switch (r.funct7) {
                            case F0_7: // SRL
                            {
                                if (r.rd != 0) {
                                    uint32_t shift = registers[r.rs2] & 31;
                                    registers[r.rd] = registers[r.rs1] >> shift;
                                }
                                break;
                            }

                            case F1_7: // DIVU
                            {
                                if (r.rd != 0) {
                                    if (registers[r.rs2] != 0) {
                                        registers[r.rd] = registers[r.rs1] / registers[r.rs2];
                                    } else {
                                        registers[r.rd] = 4294967295U; // If rs2 == 0
                                    }
                                }
                                break;
                            }

                            case F32_7: // SRA
                            {
                                if (r.rd != 0) {
                                    uint32_t shift = registers[r.rs2] & 31;
                                    registers[r.rd] = static_cast<uint32_t>((srs1 >> static_cast<int32_t>(shift)));
                                }
                                break;
                            }
                        }
                        break;
                    }

                    case F6: {
                        switch (r.funct7) {
                            case F0_7: // OR
                            {
                                if (r.rd != 0) {
                                    registers[r.rd] = registers[r.rs1] | registers[r.rs2];
                                }

                                break;
                            }
                            case F1_7: // REM
                            {
                                if (r.rd != 0) {
                                    if (registers[r.rs2] != 0) {
                                        registers[r.rd] = srs1 == INT32_MIN && srs2 == -1
                                                                  ? 0U : static_cast<uint32_t>(srs1 % srs2);
                                    } else {
                                        registers[r.rd] = registers[r.rs1];
                                    }
                                }

                                break;
                            }
                        }
                        break;
                    }

                    case F7: {
                        switch (r.funct7) {
                            case F0_7: // AND
                            {
                                if (r.rd != 0) {
                                    registers[r.rd] = registers[r.rs1] & registers[r.rs2];
                                }
                                break;
                            }
                            case F1_7: // REMU
                            {
                                if (r.rd != 0) {
                                    if (registers[r.rs2] != 0) {
                                        registers[r.rd] = registers[r.rs1] % registers[r.rs2];
                                    } else {
                                        registers[r.rd] = registers[r.rs1];
                                    }
                                }
                                break;
                            }
                        }
                        break;
                    }
                }
                progCount += 4;
                break;
            }

            case OPC_55: // LUI
            {
                U_Type u = get<U_Type>(type);

                if (u.rd != 0) {
                    registers[u.rd] = (static_cast<uint32_t>(u.imm)) << 12;
                }
                progCount += 4;
                break;
            }

            case OPC_99: {
                B_Type b = get<B_Type>(type);
                bool chahge_counter = false;

                switch (b.funct3) {
                    case F0: // BEQ
                        chahge_counter = (registers[b.rs1] == registers[b.rs2]);
                        break;
                    case F1: // BNE
                        chahge_counter = (registers[b.rs1] != registers[b.rs2]);
                        break;
                    case F4: // BLT
                        chahge_counter =
                                (static_cast<int32_t>(registers[b.rs1]) < static_cast<int32_t>(registers[b.rs2]));
                        break;
                    case F5: // BGE
                        chahge_counter =
                                (static_cast<int32_t>(registers[b.rs1]) >= static_cast<int32_t>(registers[b.rs2]));
                        break;
                    case F6: // BLTU
                        chahge_counter = (registers[b.rs1] < registers[b.rs2]);
                        break;
                    case F7: // BGEU
                        chahge_counter = (registers[b.rs1] >= registers[b.rs2]);
                        break;
                }
                if (chahge_counter) {
                    progCount += static_cast<uint32_t>(b.imm);
                } else {
                    progCount += 4;
                }
                break;
            }

            case OPC_103: // JALR
            {
                I_Type i = get<I_Type>(type);
                uint32_t target = (registers[i.rs1] + static_cast<uint32_t>(i.imm)) & ~1U;
                if (i.rd != 0) {
                    registers[i.rd] = progCount + 4;
                }
                progCount = target;
                break;
            }

            case OPC_111: // JAL
            {
                J_Type u = get<J_Type>(type);
                if (u.rd != 0) {
                    registers[u.rd] = progCount + 4;
                }
                progCount += static_cast<uint32_t>(u.imm);

                break;
            }
            case OPC_15:
                progCount += 4;
                break;
            case OPC_115:
                throw runtime_error("выполнена системная инструкция '" + instr.name + "' без обработчика ловушек");
            default:
                throw runtime_error("неподдерживаемый код операции");
        }
    }

    deque<uint32_t> totalRun(deque<Instruction> instructions) {
        while (true) {
            if (progCount % 4 != 0) throw runtime_error("счётчик команд не выровнен по 4 байтам");
            if (progCount / 4 >= instructions.size()) {
                break;
            }
            runCommand(instructions[progCount / 4]);
        }
        cout << progCount << endl;
        return registers;
    }
};


int main(int argc, char *argv[]) {
    try {
    string asm_filename;

    for (int i = 1; i < argc; i++) {
        if (static_cast<string>(argv[i]) == "--asm") {
            if (i + 1 < argc) {
                asm_filename = argv[++i];
            } else {
                throw invalid_argument("после --asm требуется имя файла");
            }
        } else {
            throw invalid_argument("неизвестный аргумент '" + string(argv[i]) + "'");
        }
    }
    if (asm_filename.empty()) throw invalid_argument("укажите файл программы: --asm <файл>");

    Parser parser(asm_filename);
    deque<Instruction> instructions = parser.parse();
    CPU CPU_LRU{};
    auto lru = CPU_LRU.totalRun(instructions);
    for (size_t i = 0; i < lru.size(); i++) {
        cout << lru[i] << " ";
    }
    cout << endl;
    return 0;
    } catch (const exception &e) {
        cerr << "Ошибка: " << e.what() << endl;
        return 1;
    }
}
