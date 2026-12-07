#include "Scanner.h"
#include <gtest/gtest.h>

TEST(LexerTests, LexerRecognisesKeywordIf) {
    auto scanned = scan("if");
    Token correct{"if", TokenType::If};
    ASSERT_TRUE(correct == scanned.at(0));
}
TEST(LexerTests, LexerRecognisesEquals) {
    auto scanned = scan("==");
    Token correct{"==", TokenType::Equals};
    ASSERT_TRUE(correct == scanned.at(0));
}

TEST(LexerTests, DoesNotGetConfusedWithKeywordPrefixIdentifier) {
    auto scanned = scan("ifNotKeyword");
    Token correct{"ifNotKeyword", TokenType::Identifier};
    std::cout << tokenTypeToString(scanned.at(0).type);
    ASSERT_EQ(correct, scanned.at(0));
}

TEST(LexerTests, LexerRecognisesElseKW) {
    auto scanned = scan("else");
    Token correct{"else", TokenType::Else};
    ASSERT_TRUE(correct == scanned.at(0));
}

TEST(LexerTests, LexerHandlesComments) {
    auto scanned = scan("else //jfajasjfjf   \n if");
    Token correctElse{"else", TokenType::Else};
    ASSERT_TRUE(correctElse == scanned.at(0));
    Token correctIf{"if", TokenType::If};
    ASSERT_TRUE(correctIf == scanned.at(1));
}

TEST(LexerTests, LexerHandlesCRLFAndLongWhitespace) {
    std::string input = "if\r\n" + std::string(100000, ' ') + "else";
    auto scanned = scan(input);
    ASSERT_EQ(scanned.size(), 2u);
    ASSERT_EQ(scanned.at(0).type, TokenType::If);
    ASSERT_EQ(scanned.at(1).type, TokenType::Else);
}
