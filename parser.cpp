

#include "parser.h"
#include "lex.h"
#include "lex.cpp"
#include "val.h"

#include <sstream>
#include <string>
#include <vector>
#include <map>
#include <iomanip>
#include <cctype>
#include <cstdlib>

map<string, bool> defVar;
map<string, bool> defConst;
map<string, Value> identVals;
map<string, int> typeVar;

string programName = "";
bool executeStmt = true;

string expressions;

namespace Parser {
	bool pushed_back = false;
	LexItem	pushed_token;

	static LexItem GetNextToken(istream& in, int& line) {
		if( pushed_back ) {
			pushed_back = false;
			return pushed_token;
		}
		return getNextToken(in, line);
	}

	static void PushBackToken(LexItem & t) {
		if( pushed_back ) {
			abort();
		}
		pushed_back = true;
		pushed_token = t;	
	}

}

static int error_count = 0;

int ErrCount()
{
    return error_count;
}

void ParseError(int line, string msg)
{
	++error_count;
	cout << line << ": " << msg << endl;
}

bool Prog(istream& in, int& line) {
	LexItem item = Parser::GetNextToken(in, line);
	if (item.GetToken() != PROGRAM) {
		return false;
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != IDENT) {
		ParseError(line, "Missing Program Name.");
		return false;
	}
	else {
		programName = item.GetLexeme();
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != SEMICOL) {
		return false;
	}
	if (!Block(in, line)) {
		ParseError(line, "Incorrect Program Body.");
		return false;
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != DOT) {
		return false;
	}
	cout << endl;
	cout << endl;
	cout << "DONE" << endl;
	return true;
}

bool Block(istream& in, int& line) {
	int numErrors = error_count;
	if (!DeclPart(in, line) && numErrors < error_count) {
		return false;
	}
	if (!CompStmt(in, line)) {
		ParseError(line, "Incorrect Program Body.");
		return false;
	}
	return true;
}

bool ConstPart(istream& in, int& line) {
	LexItem item = Parser::GetNextToken(in, line);
	if (item.GetToken() != CONST) {
		Parser::PushBackToken(item);
		return false;
	}
	int numErrors = error_count;
	while (ConstDef(in, line)) {
		item = Parser::GetNextToken(in, line);
		if (item.GetToken() != SEMICOL) {
			Parser::PushBackToken(item);
			return true;
		}
	}
	if (numErrors < error_count) {
		ParseError(line, "Syntactic error in Constants Definitions Part.");
	}
	return false;
}

bool DeclPart(istream& in, int& line) {
	int numErrors = error_count;
	if (ConstPart(in, line)) {
		return true;
	}
	else {
		if (numErrors < error_count) {
			ParseError(line, "Incorrect Constant Definition Part.");
			return false;
		}
		numErrors = error_count;
		if (VarPart(in, line)) {
			return true;
		}
		else {
			if (numErrors < error_count) {
				ParseError(line, "Syntactic error in Declaration Block.");
				ParseError(line, "Incorrect Declaration Part.");
				return false;
			}
		}
	}
	return false;
}

bool VarPart(istream& in, int& line) {
	LexItem item = Parser::GetNextToken(in, line);
	if (item.GetToken() != VAR) {
		Parser::PushBackToken(item);
		return false;
	}
	while (DeclStmt(in, line)) {
		item = Parser::GetNextToken(in, line);
		if (item.GetToken() != SEMICOL) {
			Parser::PushBackToken(item);
			return true;
		}
	}
	return false;
}

bool ConstDef(istream& in, int& line) {
	LexItem item = Parser::GetNextToken(in, line);
	if (item.GetToken() != IDENT) {
		Parser::PushBackToken(item);
		return false;
	}
	string constName = item.GetLexeme();
	auto it = defConst.find(constName);
	if (it != defConst.end()) {
		ParseError(line, "Constant Redefinition: " + constName);
	}
	else {
		defConst[constName] = false;
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != EQ) {
		Parser::PushBackToken(item);
		ParseError(line, "Incorrect constant definition syntax.");
		return false;
	}
	Value retVal;
	if (!Expr(in, line, retVal)) {
		return false;
	}
	identVals[constName] = retVal;
	defConst[constName] = true; 
	switch (retVal.GetType()) {
		case VINT:
			typeVar[constName] = INTEGER;
			break;
		case VREAL:
			typeVar[constName] = REAL;
			break;
		case VBOOL:
			typeVar[constName] = BOOLEAN;
			break;
		case VCHAR:
			typeVar[constName] = CHAR;
			break;
		case VSTRING:
			typeVar[constName] = STRING;
			break;
		default:
			break;
	}
	return true;
}

bool DeclStmt(istream& in, int& line) {
	LexItem item;
	int numErrors = error_count;
	vector<string> IdList;
	if (!IdentList(in, line, IdList)) {
		if (numErrors < error_count) {
			ParseError(line, "Incorrect identifiers list in Declaration Statement.");
		}
		return false;
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != COLON) {
		Parser::PushBackToken(item);
		return false;
	}
	item = Parser::GetNextToken(in, line);
	Token dataType;
	if (item.GetToken() != INTEGER && item.GetToken() != REAL && item.GetToken() != BOOLEAN
		&& item.GetToken() != CHAR && item.GetToken() != STRING) {
			Parser::PushBackToken(item);
			string origLexeme = item.GetLexeme();
			for (char &ch : origLexeme) {
				ch = toupper(ch);
			}
			ParseError(line, "Incorrect Declaration Type: " + origLexeme);
			return false;
		}
	else {
		dataType = item.GetToken();
	}
	for (int i = 0; i < IdList.size(); i++) {
		typeVar[IdList.at(i)] = item.GetToken();
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != ASSOP) {
		Parser::PushBackToken(item);
	}
	else {
		Value retVal;
		if (!Expr(in, line, retVal)) {
			IdList.clear();
			ParseError(line, "Incorrect initialization expression.");
			return false;
		}
		else {
			for (int i = 0; i < IdList.size(); i++) {
				if (dataType == REAL && retVal.GetType() == VINT) {
					identVals[IdList.at(i)] = Value((double)retVal.GetInt());
				}
				else {
					identVals[IdList.at(i)] = retVal;
				}
			}
		}
	}
	IdList.clear();
	return true;
}

bool Stmt(istream& in, int& line) {
	int numErrors = error_count;
	if (!StructuredStmt(in, line)) {
		if (numErrors < error_count) {
			ParseError(line, "Syntactic error in the statement.");
			return false;
		}
		numErrors = error_count;
		if (!SimpleStmt(in, line)) {
			if (numErrors < error_count) {
				ParseError(line, "Syntactic error in the statement.");
			}
			return false;
		}
		return true;
	}
	return true;
}

bool StructuredStmt(istream& in, int& line) {
	int numErrors = error_count;
	if (!IfStmt(in, line)) {
		if (numErrors < error_count) {
			ParseError(line, "Incorrect Structured Statement.");
			return false;
		}
		numErrors = error_count;
		if (!CompStmt(in, line)) {
			if (numErrors < error_count) {
				ParseError(line, "Incorrect Structured Statement.");
			}
			return false;
		}
		return true;
	}
	return true;
}

bool CompStmt(istream& in, int& line) {
	LexItem item = Parser::GetNextToken(in, line);
	if (item.GetToken() != BEGIN) {
		Parser::PushBackToken(item);
		return false;
	}
	int numErrors = error_count;
	while (Stmt(in, line)) {
		item = Parser::GetNextToken(in, line);
		if (item.GetToken() != SEMICOL) {
			if (item.GetToken() == END) {
				return true;
			}
			ParseError(line - 1, "Missing semicolon.");
			return false;
		}
		numErrors = error_count;
	}
	if (numErrors == error_count) {
		item = Parser::GetNextToken(in, line);
		if (item.GetToken() == ELSE) {
			ParseError(line, "Illegal Else-clause.");
			return false;
		}
		if (item.GetToken() == END) {
			return true;
		}
		ParseError(line, "Missing end of compound statement.");
	}
	return false;
}

bool SimpleStmt(istream& in, int& line) {
	int numErrors = error_count;
	if (!AssignStmt(in, line) && !ReadLnStmt(in, line) && !WriteLnStmt(in, line) && !WriteStmt(in, line)) {
		if (numErrors < error_count) {
			ParseError(line, "Incorrect Simple Statement.");
		}
		return false;
	}
	return true;
}

bool WriteLnStmt(istream& in, int& line) {
	LexItem item = Parser::GetNextToken(in, line);
	if (item.GetToken() != WRITELN) {
		Parser::PushBackToken(item);
		return false;
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != LPAREN) {
		Parser::PushBackToken(item);
		ParseError(line, "Missing Left Parenthesis in WriteLn statement.");
		return false;
	}
	if (!ExprList(in, line)) {
		ParseError(line, "Missing expression list for WriteLn statement.");
		return false;
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != RPAREN) {
		Parser::PushBackToken(item);
		ParseError(line, "Missing Right Parenthesis in WriteLn statement.");
		return false;
	}
	if (executeStmt)
		cout << expressions << endl;
	expressions = "";
	return true;
}

bool WriteStmt(istream& in, int& line) {
	LexItem item = Parser::GetNextToken(in, line);
	if (item.GetToken() != WRITE) {
		Parser::PushBackToken(item);
		return false;
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != LPAREN) {
		Parser::PushBackToken(item);
		return false;
	}
	if (!ExprList(in, line)) {
		return false;
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != RPAREN) {
		Parser::PushBackToken(item);
		return false;
	}
	if (executeStmt)
		cout << expressions;
	expressions = "";
	return true;
}

bool ReadLnStmt(istream& in, int& line) {
	LexItem item = Parser::GetNextToken(in, line);
	if (item.GetToken() != READLN) {
		Parser::PushBackToken(item);
		return false;
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != LPAREN) {
		Parser::PushBackToken(item);
		return false;
	}
	vector<string> varList;
	if (!VarList(in, line, varList)) {
		return false;
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != RPAREN) {
		Parser::PushBackToken(item);
		return false;
	}
	if (executeStmt) {
		for (int i = 0; i < varList.size(); i++) {
			string myVar = varList.at(i);
			auto it = typeVar.find(myVar);
			if (it != typeVar.end()) {
				string val;
				switch (it->second) {
					case INTEGER:
						cin >> varList.at(i);
						identVals[myVar] = Value(stoi(varList.at(i)));
						break;
					case REAL:
						cin >> varList.at(i);
						identVals[myVar] = Value(stod(varList.at(i)));
						break;
					case BOOLEAN:
						cin >> varList.at(i);
						identVals[myVar] = Value(varList.at(i) == "true");
						break;
					case CHAR:
						cin >> varList.at(i);
						identVals[myVar] = Value(varList.at(i).at(0));
						break;
					case STRING:
						getline(cin, val);
						identVals[myVar] = Value(val);
						break;
					default:
						break;
				}
			}
		}
	}
	return true;
}

bool IfStmt(istream& in, int& line) {
	LexItem item = Parser::GetNextToken(in, line);
	if (item.GetToken() != IF) {
		Parser::PushBackToken(item);
		return false;
	}
	item = Parser::GetNextToken(in, line);
	Value retVal;
	Parser::PushBackToken(item);
	if (!Expr(in, line, retVal)) {
		ParseError(line, "Missing if statement Logic Expression.");
		return false;
	}
	else {
		if (retVal.GetType() != VBOOL) {
			ParseError(line, "Run-Time Error-Illegal Type for If statement condition.");
			return false;
		}
		else {
			executeStmt = retVal.GetBool();
		}
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() != THEN) {
		Parser::PushBackToken(item);
		ParseError(line, "If Statement Syntax Error.");
		return false;
	}
	if (!SimpleStmt(in, line) && !StructuredStmt(in, line) && !CompStmt(in, line)) {
		ParseError(line, "Missing Statement for If-Then-Part.");
		return false;
	}
	item = Parser::GetNextToken(in, line);
	if (item.GetToken() == ELSE) {
		executeStmt = !executeStmt;
		if (!Stmt(in, line)) {
			return false;
		}
	}
	else {
		Parser::PushBackToken(item);
	}
	executeStmt = true;
	return true;
}

bool Variable(istream& in, int& line, LexItem & idtok) {
	if (idtok.GetToken() != IDENT) {
		Parser::PushBackToken(idtok);
		return false;
	}
	if (idtok.GetLexeme() == programName) {
		ParseError(line, "Illegal use of program name as a variable: " + idtok.GetLexeme());
		return false;
	}
	auto itVar = defVar.find(idtok.GetLexeme());
	auto itConst = defConst.find(idtok.GetLexeme());
	if (itVar == defVar.end() && itConst == defConst.end()) {
		ParseError(line, "Undeclared Variable: " + idtok.GetLexeme());
		return false;
	}
	return true;
}

bool AssignStmt(istream& in, int& line) {
	int numErrors = error_count;
	LexItem idtok = Parser::GetNextToken(in, line);
	if (!Variable(in, line, idtok)) {
		if (numErrors < error_count) {
			ParseError(line, "Missing Left-Hand Side Variable in Assignment statement.");
		}
		return false;
	}
	auto it = defConst.find(idtok.GetLexeme());
	if (it != defConst.end()) {
		ParseError(line, "Illegal use of constant name as a variable: " + it->first);
		ParseError(line, "Missing Left-Hand Side Variable in Assignment statement.");
		return false;
	}
	LexItem item = Parser::GetNextToken(in, line);
	if (item.GetToken() != ASSOP) {
		ParseError(line, "Missing Assignment Operator.");
		return false;
	}
	Value retVal;
	if (!Expr(in, line, retVal)) {
		ParseError(line, "Missing Expression in Assignment Statement.");
		return false;
	}
	if (executeStmt) {
		auto itTypeVar = typeVar.find(idtok.GetLexeme());
		if (itTypeVar != typeVar.end()) {
			if ((itTypeVar->second == INTEGER && retVal.GetType() == VINT)
				|| (itTypeVar->second == REAL && retVal.GetType() == VREAL)
				|| (itTypeVar->second == STRING && retVal.GetType() == VSTRING)
				|| (itTypeVar->second == CHAR && retVal.GetType() == VCHAR)
				|| (itTypeVar->second == BOOLEAN && retVal.GetType() == VBOOL)) {
				identVals[idtok.GetLexeme()] = retVal;
			}
			else if (itTypeVar->second == REAL && retVal.GetType() == VINT) {
				identVals[idtok.GetLexeme()] = Value((double) retVal.GetInt());
			}
			else {
				ParseError(line, "Illegal expression type for the assigned variable.");
				return false;
			}
		}
	}
	return true;
}

bool ExprList(istream& in, int& line) {
	Value retVal;
	while (Expr(in, line, retVal)) {
		stringstream ss;
		switch (retVal.GetType()) {
			case VINT:
				expressions += to_string(retVal.GetInt());
				break;
			case VREAL:
				ss << fixed << setprecision(2) << retVal.GetReal();
				expressions += ss.str();
				break;
			case VSTRING:
				expressions += retVal.GetString();
				break;
			case VCHAR:
				expressions.push_back(retVal.GetChar());
				break;
			case VBOOL:
				if (retVal.GetBool())
					expressions += "true";
				else
					expressions += "false";
				break;
			default:
				break;
		}
		LexItem item = Parser::GetNextToken(in, line);
		if (item.GetToken() != COMMA) {
			Parser::PushBackToken(item);
			return true;
		}
	}
	ParseError(line, "Missing Expression.");
	return false;
}

bool Expr(istream& in, int& line, Value & retVal) {
	int numRelOperators = 0;
	while (SimpleExpr(in, line, retVal)) {
		LexItem item = Parser::GetNextToken(in, line);
		if (item.GetToken() != EQ && item.GetToken() != LTHAN && item.GetToken() != GTHAN) {
			Parser::PushBackToken(item);
			if (executeStmt && retVal.GetType() == VERR) {
				ParseError(line, "Illegal operand types for an arithmetic or logical operator.");
				return false;
			}
			return true;
		}
		if (item.GetToken() == EQ || item.GetToken() == LTHAN || item.GetToken() == GTHAN) {
			numRelOperators++;
			Value prevValObj = retVal;
			if (!SimpleExpr(in, line, retVal)) {
				ParseError(line, "Missing second operand for relational operator.");
				return false;
			}
			else {
				switch (item.GetToken()) {
					case EQ:
						retVal = (prevValObj == retVal);
						break;
					case LTHAN:
						retVal = (prevValObj < retVal);
						break;
					case GTHAN:
						retVal = (prevValObj > retVal);
						break;
					default:
						break;
				}
			}
			return true;
		}
		if (numRelOperators > 1) {
			ParseError(line, "Illegal Relational Expression.");
			return false;
		}
	}
	return false;
}

bool IdentList(istream& in, int& line, vector<string> & IdList) {
	LexItem item = Parser::GetNextToken(in, line);
	while (item.GetToken() == IDENT) {
		string varName = item.GetLexeme();
		auto itConst = defConst.find(varName);
		if (itConst != defConst.end()) {
			ParseError(line, "Illegal use of a constant name as a variable: " + varName);
			return false;
		}
		auto itVar = defVar.find(varName);
		if (itVar != defVar.end()) {
			ParseError(line, "Variable Redefinition: " + varName);
            return false;
		}
		else {
		    defVar[varName] = false;
			IdList.push_back(varName);
		}
		item = Parser::GetNextToken(in, line);
		if (item.GetToken() != COLON) {
			if (item.GetToken() != COMMA) {
				Parser::PushBackToken(item);
				ParseError(line, "Missing comma in declaration statement.");
				return false;
			}
		}
		else {
			Parser::PushBackToken(item);
			return true;
		}
		item = Parser::GetNextToken(in, line);
	}
	Parser::PushBackToken(item);
	return false;
}

bool VarList(istream& in, int& line, vector<string> & varList) {
	LexItem idtok = Parser::GetNextToken(in, line);
	while (Variable(in, line, idtok)) {
		varList.push_back(idtok.GetLexeme());
		idtok = Parser::GetNextToken(in, line);
		if (idtok.GetToken() != COMMA) {
			Parser::PushBackToken(idtok);
			return true;
		}
		else {
			idtok = Parser::GetNextToken(in, line);
		}
	}
	return false;
}

bool SimpleExpr(istream& in, int& line, Value & retVal) {
	LexItem item;
	int origLineNum = line;
	while (Term(in, line, retVal)) {
		item = Parser::GetNextToken(in, line);
		while (item.GetToken() == PLUS || item.GetToken() == MINUS || item.GetToken() == OR) {
			Value prevValObj = retVal;
			if (!Term(in, line, retVal)) {
				ParseError(line, "Missing operand after operator.");
				return false;
			}
			else {
				if (executeStmt) {
					switch (item.GetToken()) {
						case PLUS:
							retVal = prevValObj + retVal;
							break;
						case MINUS:
							retVal = prevValObj - retVal;
							break;
						case OR:
							retVal = prevValObj || retVal;
							break;
						default:
							break;
					}
				}
			}
			item = Parser::GetNextToken(in, line);
		}
		if (item.GetToken() == SEMICOL || line != origLineNum || item.GetToken() == END) {
			Parser::PushBackToken(item);
			return true;
		}
		else if (item.GetToken() != EQ && item.GetToken() != LTHAN && item.GetToken() != GTHAN && item.GetToken() != RPAREN && item.GetToken() != THEN && item.GetToken() != COMMA) {
			Parser::PushBackToken(item);
			ParseError(line, "Unrecognized Input Pattern.\n(Invalid character for starting a token \"" + item.GetLexeme() + "\")");
			return false;
		}
		Parser::PushBackToken(item);
		return true;
	}
	return false;
}

bool Term(istream& in, int& line, Value & retVal) {
	LexItem item;
	while (SFactor(in, line, retVal)) {
		item = Parser::GetNextToken(in, line);
		while (item.GetToken() == MULT || item.GetToken() == DIV || item.GetToken() == IDIV || item.GetToken() == MOD || item.GetToken() == AND) {
			Value prevValObj = retVal;
			if (!SFactor(in, line, retVal)) {
				ParseError(line, "Missing operand after operator.");
				return false;
			}
			else {
				if (executeStmt) {
					switch (item.GetToken()) {
						case MULT:
							retVal = prevValObj * retVal;
							break;
						case DIV:
							if ((retVal.IsInt() && retVal.GetInt() == 0)
								|| (retVal.IsReal() && retVal.GetReal() == 0)) {
									ParseError(line, "Run-Time Error-Illegal division by Zero");
									return false;
								}
							retVal = prevValObj / retVal;
							break;
						case IDIV:
							if (!retVal.IsInt() || !prevValObj.IsInt()) {
								ParseError(line, "Invalid non-integer operands for the DIV operator.");
								return false;
							}
							retVal = prevValObj.idiv(retVal);
							break;
						case MOD:
							if (!retVal.IsInt() || !prevValObj.IsInt()) {
								ParseError(line, "Invalid non-integer operands for the MOD operator.");
								return false;
							}
							retVal = prevValObj % retVal;
							break;
						case AND:
							retVal = prevValObj && retVal;
							break;
						default:
							break;	
					}
				}
			}
			item = Parser::GetNextToken(in, line);
		}
		if (item.GetToken() != MULT && item.GetToken() != DIV && item.GetToken() != IDIV && item.GetToken() != MOD && item.GetToken() != AND) {
			Parser::PushBackToken(item);
			return true;
		}
	}
	return false;
}

bool SFactor(istream& in, int& line, Value & retVal) {
	bool signedFactor = false;
	LexItem item = Parser::GetNextToken(in, line);
	if (item.GetToken() != MINUS && item.GetToken() != PLUS && item.GetToken() != NOT) {
		Parser::PushBackToken(item);
	}
	else {
		signedFactor = true;
	}
	if (!Factor(in, line, 0, retVal)) {
		return false;
	}
	if (signedFactor) {
		if (item.GetToken() == MINUS) {
			if (retVal.GetType() == VINT) {
				retVal.SetInt(-1*retVal.GetInt());
			}
			else if (retVal.GetType() == VREAL) {
				retVal.SetReal(-1*retVal.GetReal());
			}
			else if (retVal.GetType() == VSTRING) {
				retVal = -retVal;
			}
		}
		if (item.GetToken() == PLUS || item.GetToken() == MINUS) {
			if (retVal.GetType() != VINT && retVal.GetType() != VREAL && retVal.GetType() != VSTRING) {
				ParseError(line, "Illegal Operand Type for Sign/NOT Operator.");
				return false;
			}
		}
		if (item.GetToken() == NOT) {
			if (retVal.GetType() != VBOOL) {
				ParseError(line, "Illegal Operand Type for NOT Operator.");
				return false;
			}
			else {
				retVal = !retVal;
			}
		}
	}
	return true;
}

bool Factor(istream& in, int& line, int sign, Value & retVal) {
	LexItem item = Parser::GetNextToken(in, line);
	if (item.GetToken() != IDENT
		&& item.GetToken() != ICONST 
		&& item.GetToken() != RCONST
		&& item.GetToken() != SCONST
		&& item.GetToken() != BCONST
		&& item.GetToken() != CCONST) {
			if (item.GetToken() != LPAREN) {
				Parser::PushBackToken(item);
				return false;
			}
			if (!Expr(in, line, retVal)) {
				return false;
			}
			item = Parser::GetNextToken(in, line);
			if (item.GetToken() != RPAREN) {
				ParseError(line, "Missing right parenthesis after expression.");
				Parser::PushBackToken(item);
				return false;
			}
			return true;
		}
	auto it = identVals.find(item.GetLexeme());
	switch (item.GetToken()) {
		case IDENT:
			if (executeStmt) {
				if (it != identVals.end()) {
					retVal = it->second;
				}
				else {
					ParseError(line, "Using a variable before being assinged: " + item.GetLexeme());
					return false;
				}
			}
			break;
		case ICONST:
			retVal = Value(stoi(item.GetLexeme()));
			break;
		case RCONST:
			retVal = Value(stod(item.GetLexeme()));
			break;
		case BCONST:
			retVal = Value(item.GetLexeme() == "true");
			break;
		case SCONST:
			retVal = Value(item.GetLexeme());
			break;
		case CCONST:
			retVal = Value(item.GetLexeme().at(0));
			break;
		default:
			break;
	}
	return true;
}