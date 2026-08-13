#include <iostream>
#include <fstream>
#include <sstream>
#include <string>
#include <map>
#include <vector>
#include <algorithm>
#include <optional>
#include <cstdlib>
#include <cctype>

#include "lex.h"

using namespace std;

bool comment = false;
string commentSymbol = ""; 
bool stringStarted = false;
string str = "";
bool delimiterProcessed = true;

static const std::map<std::string, Token> mapKeywordToToken = {
    { "if", IF },
    { "else", ELSE },
    { "writeln", WRITELN },
    { "write", WRITE },
    { "readln", READLN },
    { "integer", INTEGER },
    { "real", REAL },
    { "boolean", BOOLEAN },
    { "char", CHAR },
    { "string", STRING },
    { "begin", BEGIN },
    { "end", END },
    { "var", VAR },
    { "const", CONST },
    { "then", THEN },
    { "program", PROGRAM },
    { "and", AND },
    { "div", IDIV },
    { "mod", MOD },
    { "not", NOT },
    { "or", OR }
};

static const std::map<std::string, Token> mapOperatorToToken = {
    { "+", PLUS },
    { "-", MINUS },
    { "*", MULT },
    { "/", DIV },
    { "div", IDIV },
    { "mod", MOD },
    { ":=", ASSOP },
    { "=", EQ },
    { ">", GTHAN },
    { "<", LTHAN },
    { "and", AND },
    { "or", OR },
    { "not", NOT }
};

static const std::map<char, Token> mapDelimiterToToken = {
    { ',', COMMA },
    { ';', SEMICOL },
    { '(', LPAREN },
    { ')', RPAREN },
    { '{', LBRACE },
    { '}', RBRACE },
    { '.', DOT },
    { ':', COLON }
};

bool isIDENT(string lexeme) {
    if (!isalpha(lexeme.at(0)))
        return false;
    for (int i = 1; i < lexeme.length(); i++) {
        if (!isalpha(lexeme.at(i)) && !isdigit(lexeme.at(i)) && lexeme.at(i) != '_' && lexeme.at(i) != '$') {
            return false;
        }
    }  
    return true;
}

bool isRCONST(string lexeme) {
    if (lexeme.at(0) == '.' || lexeme.at(lexeme.length() - 1) == '.') {
        return false;
    }
    if (lexeme.find('.') == string::npos && lexeme.find('e') == string::npos) {
        return false;
    }
    if (count(lexeme.begin(), lexeme.end(), '.') > 1 || count(lexeme.begin(), lexeme.end(), 'e') > 1) {
        return false;
    }
    for (int i = 0; i < lexeme.length(); i++) {
        if (!isdigit(lexeme.at(i)) && lexeme.at(i) != '.' && lexeme.at(i) != 'e' && lexeme.at(i) != '+' && lexeme.at(i) != '-') {
            return false;
        }
    }
    if (lexeme.find('e') != string::npos) {
        int indexE = lexeme.find('e');
        if (lexeme.find('.') == string::npos || lexeme.find('.') > indexE) {
            return false;
        }
    }
    return true;
}

bool isICONST(string lexeme) {
    return isdigit(lexeme.at(0));
}

bool isBCONST(string lexeme) {
    if (lexeme == "true" || lexeme == "false") {
        return true;
    }
    return false;
}

bool isCCONST(string lexeme) {
    if (lexeme.length() == 1 && !isdigit(lexeme.at(0))) {
        return true;
    }
    return false;
}

bool isSCONST(string lexeme) {
    if (lexeme.at(0) == '\'' && lexeme.at(lexeme.length() - 1) == '\'') {
        return true;
    }
    return false;
}

LexItem getDelimiter(char ch, int linenum) {
    auto itDelimiter = mapDelimiterToToken.find(ch);
    if (itDelimiter != mapDelimiterToToken.end()) {
        Token token = itDelimiter->second;
        string strDelimiter(1, ch);
        LexItem delimiter = LexItem(token, strDelimiter, linenum);
        return delimiter;
    }
    return LexItem();
}

LexItem getNextToken(istream& in, int& linenum) {
    LexItem item;
    int c = in.get();
    if (c == EOF) {
        if (comment) {
            string lexeme = "Error in line (" + to_string(linenum + 1) + ") Missing closing symbol(s) for a comment \"" + commentSymbol + "\"";
            item = LexItem(ERR, lexeme, linenum + 1);
        }
        else {
            item = LexItem(DONE, "", linenum + 1);
        }
        return item;
    }
    char ch = static_cast<char>(c);
    if (ch == '\r') {
        return getNextToken(in, linenum);
    }
    string origLexeme = "";
    char prevCh = '\0';
    while (ch != ' ' && ch != '\t' && ch != '\r' && ch != EOF) {
        if ((ch == '\n' || ch == ',' || ch == ';' || ch == '(' || ch == '=' 
            || (ch == ':' && origLexeme.length() > 0)
            || (isdigit(prevCh) && tolower(ch) == 'e' && origLexeme.find('\'') == string::npos && !stringStarted && origLexeme.find('.') == string::npos) 
            || ((ch == '-' || ch == '+') && ((origLexeme.find('E') == string::npos && origLexeme.find('e') == string::npos) || origLexeme.find('.') == string::npos)) 
            || (ch == '.' && origLexeme.length() > 0 && !isdigit(prevCh)) 
            || (prevCh != '*' && ch == ')')) 
            && delimiterProcessed) {
            in.unget();
            delimiterProcessed = false;
            break;
        }
        if (ch == '\n' && stringStarted) {
            string lexeme = "Error in line (" + to_string(linenum + 1) + ") New line is not allowed within string literal \"" + str.substr(0, str.length() - 1) + "\"";
            return LexItem(ERR, lexeme, linenum + 1);
        }
        if (ch != '\n') {
            origLexeme += ch;
            delimiterProcessed = true;
            prevCh = ch;
            c = in.get();
            if (c == EOF)
                break;
            ch = static_cast<char>(c);
            if (prevCh == ':' && ch == '=') {
                origLexeme += ch;
                break;
            }
            if (prevCh == '(' && ch == '*') {
                origLexeme += ch;
                break;
            }
            if (prevCh == ':' && ch != '=') {
                in.unget();
                break;
            }
            if (prevCh == '(' && ch != '*') {
                in.unget();
                break;
            }
            if (prevCh == '.' && isdigit(ch) && origLexeme.length() == 1) {
                in.unget();
                break;
            }
            if ((prevCh == '-' || prevCh == '+') && isdigit(ch) 
                && count(origLexeme.begin(), origLexeme.end(), 'E') == 0 
                && count(origLexeme.begin(), origLexeme.end(), 'e') == 0) {
                in.unget();
                break;
            }
            if (prevCh == '.' && !isdigit(ch)) {
                if (origLexeme == ".") {
                    if (ch == '\n') {
                        linenum++;
                    }
                    if (!comment) {
                        return LexItem(DOT, origLexeme, linenum);
                    }
                    else {
                        return getNextToken(in, linenum);
                    }
                }
                in.unget();
                in.unget();
                origLexeme = origLexeme.substr(0, origLexeme.length() - 1);
                break;
            }
        }
        else {
            linenum++;
            delimiterProcessed = true;
            return getNextToken(in, linenum);
        }
    }
    /*
    for (unsigned char c : origLexeme) {
        std::cout << "\\x" << std::hex << std::setw(2) << std::setfill('0') << static_cast<int>(c) << " ";
        std::cout << static_cast<int>(c) << " ";
    }
    std::cout << std::dec << std::endl;
    */
    auto it = std::find_if_not(origLexeme.begin(), origLexeme.end(), [](unsigned char ch) {
        return std::isspace(ch);
    });
    origLexeme.erase(origLexeme.begin(), it);
    string lexeme = origLexeme;
    for (char &c : lexeme) {
        c = tolower(c);
    }
    if (lexeme.length() == 0) {
        return getNextToken(in, linenum);
    }
    else if (lexeme.length() > 0) {
        Token token;
        if ((lexeme.length() >= 1 && lexeme.substr(lexeme.length() - 1) == "}") || 
            (lexeme.length() >= 2 && lexeme.substr(lexeme.length() - 2) == "*)")) {
            comment = false;
            commentSymbol = "";
            return getNextToken(in, linenum);
        }
        if (lexeme.length() != 0) {
            if ((lexeme.length() >= 1 && lexeme.substr(0, 1) == "{") ||
                (lexeme.length() >= 2 && lexeme.substr(0, 2) == "(*")) {
                if (comment) {
                    string newCommentSymbol;
                    if (lexeme.substr(0, 1) == "{") {
                        newCommentSymbol = "{";
                    }
                    else {
                        newCommentSymbol = "(*";
                    }
                    if (commentSymbol == newCommentSymbol) {
                        string lexeme = "Error in line (" + to_string(linenum + 1) + ") Invalid nesting of comments \"" + commentSymbol + commentSymbol + "\"";
                        LexItem item = LexItem(ERR, lexeme, linenum);
                        return item;
                    }
                }
                else {
                    comment = true;
                    if (lexeme.substr(0, 1) == "{") {
                        commentSymbol = "{";
                    }
                    else {
                        commentSymbol = "(*";
                    }
                    return getNextToken(in, linenum);
                }
            }
            else if (comment) {
                return getNextToken(in, linenum);
            }
            else if (!comment) {
                auto it = mapOperatorToToken.find(lexeme);
                if (it != mapOperatorToToken.end()) {
                    token = it->second;
                    item = LexItem(token, lexeme, linenum);
                    return item;
                }
                else if (count(lexeme.begin(), lexeme.end(), '.') > 1) {
                    int index = lexeme.find('.');
                    index = lexeme.find('.', index + 1) + 2;
                    lexeme = "Error in line (" + to_string(linenum + 1) + ") Invalid floating-point constant \"" + lexeme.substr(0, index) + "\"";
                    item = LexItem(ERR, lexeme, linenum + 1);
                    return item;
                }
                else if (isdigit(lexeme.at(0)) && count(lexeme.begin(), lexeme.end(), 'e') > 1) {
                    int indexFirstE = lexeme.find('e');
                    int indexSecondE = lexeme.find('e', indexFirstE + 1);
                    if (abs(indexFirstE - indexSecondE) == 1) {
                        lexeme = "Error in line (" + to_string(linenum + 1) + ") Invalid exponent for a floating-point constant \"" + origLexeme.substr(0, indexSecondE + 1) + "\"";
                    }
                    else {
                        lexeme = "Error in line (" + to_string(linenum + 1) + ") Invalid exponent for floating-point constant \"" + origLexeme.substr(0, indexSecondE + 1) + "\"";
                    }
                    item = LexItem(ERR, lexeme, linenum + 1);
                    return item;
                }
                else if (isRCONST(lexeme)) {
                    int indexPlus = origLexeme.find('+');
                    int indexMinus = origLexeme.find('-');
                    int index = max(indexPlus, indexMinus) + 1;
                    if (indexPlus != string::npos && indexMinus != string::npos) {
                        if (abs(indexPlus - indexMinus) == 1) {
                            lexeme = "Error in line (" + to_string(linenum + 1) + ") Invalid exponent for floating-point constant \"" + origLexeme.substr(0, index) + "\"";
                            return LexItem(ERR, lexeme, linenum + 1);
                        }
                    }
                    token = RCONST;
                    item = LexItem(token, origLexeme, linenum);
                    return item;
                }
                else if (!stringStarted && isICONST(lexeme)) {
                    for (int i = 0; i < lexeme.length(); i++) {
                        if (!isdigit(lexeme.at(i))) {
                            lexeme = lexeme.substr(0, i);
                            break;
                        }
                    }
                    token = ICONST;
                    item = LexItem(token, lexeme, linenum);
                    return item;
                }
                else if (isBCONST(lexeme)) {
                    token = BCONST;
                    item = LexItem(token, lexeme, linenum);
                    return item;
                }
                else if (lexeme.at(0) == '\"') {
                    lexeme = "Error in line (" + to_string(linenum + 1) + ") Invalid character for starting a token " + "\"\"\"";
                    item = LexItem(ERR, lexeme, linenum + 1);
                    return item;
                }
                else if (lexeme.at(0) == '\'' || stringStarted) {
                    stringStarted = true;
                    str += origLexeme + " ";
                    if (count(str.begin(), str.end(), '\'') == 2) {
                        stringStarted = false;
                        str = str.substr(0, str.find_last_of('\'') + 1);
                        item = LexItem(SCONST, str, linenum);
                        str = "";
                        return item;
                    }
                    return getNextToken(in, linenum);
                }
                else if (lexeme.find('(') != string::npos || lexeme.find(')') != string::npos) {
                    if (lexeme.find('(') != string::npos) {
                        item = LexItem(LPAREN, "(", linenum);
                        return item;
                    }
                    if (lexeme.find(')') != string::npos) {
                        item = LexItem(RPAREN, ")", linenum);
                        return item;
                    }
                }
                else {
                    if (lexeme.length() == 1) {
                        item = getDelimiter(lexeme.at(0), linenum);
                    }
                    if (item.GetToken() == ERR) {
                        item = id_or_kw(lexeme, linenum);
                    }
                    return item;
                }
            }
        }
    }
    return item;
}
/*
int main(int argc, char *argv[]) {

    if (argc < 2) {
        cerr << "NO SPECIFIED INPUT FILE." << endl;
        exit(1);
    }

    string fileName = argv[1];

    vector<string> options;
    for (int i = 2; i < argc; i++) {
        options.push_back(argv[i]);
    }

    int numFiles = 0;
    for (int i = 1; i < argc; i++) {
        if (string(argv[i]).length() > 0 && string(argv[i])[0] != '-') {
            numFiles++;
        }
    }
    if (numFiles > 1) {
        cout << "ONLY ONE FILE NAME IS ALLOWED." << endl;
        exit(1);
    }

    ifstream fin(fileName);

    if (!fin) {
        cerr << "CANNOT OPEN THE FILE " << fileName << endl;
        exit(1);
    }
    
    int numLines = 0;

    LexItem item = getNextToken(fin, numLines);
    vector<LexItem> allItems;
    allItems.push_back(item);
    int numTokens = 0;
    int numKeywordsAndIdents = 0;
    int numNumbers = 0;
    int numBooleans = 0;
    int numStrings = 0;
    map<string, int> identifiers;
    map<string, int> keywords;
    map<string, int> integers;
    map<string, int> reals;
    map<string, int> strings;

    while (item.GetToken() != ERR && item.GetToken() != DONE) {
        if ((item.GetToken() >= 0 && item.GetToken() <= 15)
            || item.GetToken() == AND || item.GetToken() == IDIV
            || item.GetToken() == MOD || item.GetToken() == NOT
            || item.GetToken() == OR) {
            numKeywordsAndIdents++;
            auto it = keywords.find(item.GetLexeme());
            if (it != keywords.end()) {
                int occurrences = it->second;
                keywords[item.GetLexeme()] = ++occurrences;
            }
            else {
                keywords[item.GetLexeme()] = 1;
            }
        }
        if (item.GetToken() == IDENT) {
            numKeywordsAndIdents++;
            auto it = identifiers.find(item.GetLexeme());
            if (it != identifiers.end()) {
                int occurrences = it->second;
                identifiers[item.GetLexeme()] = ++occurrences;
            }
            else {
                identifiers[item.GetLexeme()] = 1;
            }
        }
        if (item.GetToken() == ICONST) {
            numNumbers++;
            auto it = integers.find(item.GetLexeme());
            if (it != integers.end()) {
                int occurrences = it->second;
                integers[item.GetLexeme()] = ++occurrences;
            }
            else {
                integers[item.GetLexeme()] = 1;
            }
        }
        if (item.GetToken() == RCONST) {
            numNumbers++;
            auto it = reals.find(item.GetLexeme());
            if (it != reals.end()) {
                int occurrences = it->second;
                reals[item.GetLexeme()] = ++occurrences;
            }
            else {
                reals[item.GetLexeme()] = 1;
            }
        }
        if (item.GetToken() == BCONST) {
            numBooleans++;
        }
        if (item.GetToken() == SCONST) {
            numStrings++;
            auto it = strings.find(item.GetLexeme());
            if (it != strings.end()) {
                int occurrences = it->second;
                strings[item.GetLexeme()] = ++occurrences;
            }
            else {
                strings[item.GetLexeme()] = 1;
            }
        }
        numTokens++;
        item = getNextToken(fin, numLines);
        allItems.push_back(item);
    }
    
    for (int i = 0; i < options.size(); i++) {
        if (options[i] != "-all" && options[i] != "-num" && options[i] != "-str" && options[i] != "-ids") {
            cout << "UNRECOGNIZED FLAG {" << options[i] << '}' << endl; 
            exit(0);
        }
    }
    if (numTokens == 0) {
        cout << "Empty File." << endl;
    }
    else {
        if (options.size() == 0) {
            cout << endl;
            cout << "Lines: " << numLines << endl;
            cout << "Total Tokens: " << numTokens << endl;
            cout << "Identifiers & Keywords: " << numKeywordsAndIdents << endl;
            cout << "Numbers: " << numNumbers << endl;
            cout << "Booleans: " << numBooleans << endl;
            cout << "Strings: " << numStrings << endl;
        }
        bool summaryPrinted = false;
        for (int index = 0; index < options.size(); index++) {
            if (options[index] == "-num") {
                bool error = false;
                for (int i = 0; i < allItems.size(); i++) {
                    if (allItems[i].GetToken() == ERR) {
                        cout << allItems[i] << endl;
                        error = true;
                    }
                }
                if (error) {
                    break;
                }     
                else {
                    if (!summaryPrinted) {
                        cout << endl;
                        cout << "Lines: " << numLines << endl;
                        cout << "Total Tokens: " << numTokens << endl;
                        cout << "Identifiers & Keywords: " << numKeywordsAndIdents << endl;
                        cout << "Numbers: " << numNumbers << endl;
                        cout << "Booleans: " << numBooleans << endl;
                        cout << "Strings: " << numStrings << endl;
                        summaryPrinted = true;
                    }
                    string integerOutput = "";
                    cout << "INTEGERS:" << endl;
                    map<string, int>::iterator it;
                    for (it = integers.begin(); it != integers.end(); ++it) {
                        integerOutput += (it->first + " (" + to_string(it->second) + "), ");
                    }
                    integerOutput = integerOutput.substr(0, integerOutput.length() - 2);
                    cout << integerOutput << endl;
                    string realOutput = "";
                    cout << "REALS:" << endl;
                    for (it = reals.begin(); it != reals.end(); ++it) {
                        realOutput += (it->first + " (" + to_string(it->second) + "), ");
                    }
                    realOutput = realOutput.substr(0, realOutput.length() - 2);
                    cout << realOutput << endl;
                }
            }
            if (options[index] == "-all") {
                for (int i = 0; i < allItems.size(); i++) {
                    if (allItems[i].GetToken() != DONE)
                        cout << allItems[i] << endl;
                }
            }
            if (options[index] == "-str") {
                string stringOutput = "";
                cout << "STRINGS:" << endl;
                map<string, int>::iterator it;
                for (it = strings.begin(); it != strings.end(); ++it) {
                    stringOutput += (it->first + " (" + to_string(it->second) + "), ");
                }
                stringOutput = stringOutput.substr(0, stringOutput.length() - 2);
                cout << stringOutput << endl;
            }
            if (options[index] == "-ids") {
                if (!summaryPrinted) {
                    cout << endl;
                    cout << "Lines: " << numLines << endl;
                    cout << "Total Tokens: " << numTokens << endl;
                    cout << "Identifiers & Keywords: " << numKeywordsAndIdents << endl;
                    cout << "Numbers: " << numNumbers << endl;
                    cout << "Booleans: " << numBooleans << endl;
                    cout << "Strings: " << numStrings << endl;
                    summaryPrinted = true;
                }
                if (identifiers.size() > 0) {
                    string identifierOutput = "";
                    cout << "IDENTIFIERS:" << endl;
                    map<string, int>::iterator it;
                    for (it = identifiers.begin(); it != identifiers.end(); ++it) {
                        identifierOutput += (it->first + " (" + to_string(it->second) + "), ");
                    }
                    identifierOutput = identifierOutput.substr(0, identifierOutput.length() - 2);
                    cout << identifierOutput;
                }
                if (keywords.size() > 0) {
                    string keywordOutput = "";
                    cout << endl << "KEYWORDS:" << endl;
                    map<string, int>::iterator it;
                    for (it = keywords.begin(); it != keywords.end(); ++it) {
                        keywordOutput += (it->first + " (" + to_string(it->second) + "), ");
                    }
                    keywordOutput = keywordOutput.substr(0, keywordOutput.length() - 2);
                    cout << keywordOutput << endl;
                }
            }
        }
            
    }    
    return 0;
}
*/

LexItem id_or_kw(const string& lexeme, int linenum) {
    Token token;
    auto it = mapKeywordToToken.find(lexeme);
    if (it != mapKeywordToToken.end()) {
        token = it->second;
        LexItem item = LexItem(token, lexeme, linenum);
        return item;
    }
    else {
        token = IDENT;
        LexItem item = LexItem(token, lexeme, linenum);
        return item;
    }
}

ostream& operator<<(ostream& out, const LexItem& tok) {
    switch (tok.GetToken()) {
        case IF: out << "IF"; break;
        case ELSE: out << "ELSE"; break;
        case WRITELN: out << "WRITELN"; break;
        case WRITE: out << "WRITE"; break;
        case READLN: out << "READLN"; break;
        case INTEGER: out << "INTEGER"; break;
        case REAL: out << "REAL"; break;
        case BOOLEAN: out << "BOOLEAN"; break;
        case CHAR: out << "CHAR"; break;
        case STRING: out << "STRING"; break;
        case BEGIN: out << "BEGIN"; break;
        case END: out << "END"; break;
        case VAR: out << "VAR"; break;
        case CONST: out << "CONST"; break;
        case THEN: out << "THEN"; break;
        case PROGRAM: out << "PROGRAM"; break;
        case IDENT: out << "IDENT"; break;
        case TRUE: out << "TRUE"; break;
        case FALSE: out << "FALSE"; break;
        case ICONST: out << "ICONST"; break;
        case RCONST: out << "RCONST"; break;
        case SCONST: out << "SCONST"; break;
        case BCONST: out << "BCONST"; break;
        case CCONST: out << "CCONST"; break;
        case PLUS: out << "PLUS"; break;
        case MINUS: out << "MINUS"; break;
        case MULT: out << "MULT"; break;
        case DIV: out << "DIV"; break;
        case IDIV: out << "IDIV"; break;
        case MOD: out << "MOD"; break;
        case ASSOP: out << "ASSOP"; break;
        case EQ: out << "EQ"; break;
        case GTHAN: out << "GTHAN"; break;
        case LTHAN: out << "LTHAN"; break;
        case AND: out << "AND"; break;
        case OR: out << "OR"; break;
        case NOT: out << "NOT"; break;
        case COMMA: out << "COMMA"; break;
        case SEMICOL: out << "SEMICOL"; break;
        case LPAREN: out << "LPAREN"; break;
        case RPAREN: out << "RPAREN"; break;
        case LBRACE: out << "LBRACE"; break;
        case RBRACE: out << "RBRACE"; break;
        case DOT: out << "DOT"; break;
        case COLON: out << "COLON"; break;
        case ERR: out << "ERR"; break;
        case DONE: out << "DONE"; break;
        default: out << "UNKNOWN";
    }
    if (tok.GetToken() == IDENT)
        out << ": <" << tok.GetLexeme() << ">";
    else if (tok.GetToken() == ERR || tok.GetToken() == SCONST)
        out << ": " << tok.GetLexeme();
    else
        out << ": \"" << tok.GetLexeme() << "\"";
    return out;
}