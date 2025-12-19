#include <bits/stdc++.h>
using namespace std;

struct Pos { int line = 1, col = 1; };

struct ParseError : runtime_error {
    Pos pos;
    ParseError(const string &msg, Pos p) : runtime_error(msg), pos(p) {}
};

/* ---------------- Value ---------------- */
struct Value {
    enum Type { NIL, NUMBER, STRING, ARRAY, OBJECT, REF } type = NIL;
    double number = 0.0;
    string str;                     // для STRING или REF (имя)
    vector<Value> arr;
    map<string, Value> obj;

    Value() : type(NIL) {}
    static Value makeNumber(double v){ Value x; x.type = NUMBER; x.number = v; return x; }
    static Value makeString(const string &s){ Value x; x.type = STRING; x.str = s; return x; }
    static Value makeArray(vector<Value> a){ Value x; x.type = ARRAY; x.arr = move(a); return x; }
    static Value makeObject(map<string, Value> m){ Value x; x.type = OBJECT; x.obj = move(m); return x; }
    static Value makeRef(const string &name){ Value x; x.type = REF; x.str = name; return x; }
};

/* ---------------- Lexer ---------------- */
enum TokType {
    T_EOF, T_NUMBER, T_STRING, T_IDENT,
    T_LBRACK, T_RBRACK, T_LP, T_RP,
    T_COMMA, T_ARROW, T_TABLE,
    T_ASSIGN, T_SEMI, T_DOT_LP
};

struct Token {
    TokType type = T_EOF;
    string text;
    Pos pos;
};

struct Lexer {
    string s;
    size_t p = 0;
    Pos pos = {1,1};

    Lexer() = default;
    explicit Lexer(const string &input): s(input) {}

    char peek() const { return p < s.size() ? s[p] : '\0'; }
    char getc(){
        char c = peek();
        if(c == '\n'){ pos.line++; pos.col = 1; }
        else pos.col++;
        if(p < s.size()) p++;
        return c;
    }
    bool startswith(const string &t) const {
        return s.compare(p, t.size(), t) == 0;
    }
    void skipSpace(){
        while(true){
            char c = peek();
            if(c == '\0') break;
            if(isspace((unsigned char)c)){
                getc();
            } else if (startswith("//")) {
                // comment to end of line
                while(peek() && peek() != '\n') getc();
            } else break;
        }
    }

    Token next(){
        skipSpace();
        Token tok; tok.pos = pos;
        char c = peek();
        if(c == '\0'){ tok.type = T_EOF; tok.text = ""; return tok; }

        // keywords / multi-char
        if(startswith("table")){
            size_t len = 5;
            char after = (p + len < s.size()) ? s[p + len] : '\0';
            if(after == 0 || (!isalnum((unsigned char)after) && after != '_')){
                for(size_t i = 0; i < len; ++i) getc();
                tok.type = T_TABLE; tok.text = "table"; return tok;
            }
        }
        if(startswith("=>")){ getc(); getc(); tok.type = T_ARROW; tok.text = "=>"; return tok; }
        if(startswith("<-")){ getc(); getc(); tok.type = T_ASSIGN; tok.text = "<-"; return tok; }
        if(startswith(".(")){ getc(); getc(); tok.type = T_DOT_LP; tok.text = ".("; return tok; }

        // single chars
        if(c == '['){ getc(); tok.type = T_LBRACK; tok.text = "["; return tok; }
        if(c == ']'){ getc(); tok.type = T_RBRACK; tok.text = "]"; return tok; }
        if(c == '('){ getc(); tok.type = T_LP; tok.text = "("; return tok; }
        if(c == ')'){ getc(); tok.type = T_RP; tok.text = ")"; return tok; }
        if(c == ','){ getc(); tok.type = T_COMMA; tok.text = ","; return tok; }
        if(c == ';'){ getc(); tok.type = T_SEMI; tok.text = ";"; return tok; }

        // string literal single quotes
        if(c == '\''){
            getc(); // consume opening '
            string out;
            while(peek() && peek() != '\''){
                char ch = getc();
                if(ch == '\\'){
                    char nx = peek();
                    if(nx == 'n'){ getc(); out.push_back('\n'); }
                    else if(nx == 't'){ getc(); out.push_back('\t'); }
                    else if(nx == '\\'){ getc(); out.push_back('\\'); }
                    else if(nx == '\''){ getc(); out.push_back('\''); }
                    else {
                        // unknown escape — keep backslash and next char as-is
                        out.push_back('\\');
                        if(peek()) out.push_back(getc());
                    }
                } else {
                    out.push_back(ch);
                }
            }
            if(peek() == '\'') getc(); // consume closing '
            tok.type = T_STRING; tok.text = out; return tok;
        }

        // number: optional '-', digits, optional .digits, optional e/E ±digits
        if(c == '-' || isdigit((unsigned char)c) || (c == '.' && p+1 < s.size() && isdigit((unsigned char)s[p+1]))){
            size_t st = p;
            if(peek() == '-') getc();
            bool seenDigit = false;
            while(isdigit((unsigned char)peek())){ seenDigit = true; getc(); }
            if(peek() == '.'){ getc(); while(isdigit((unsigned char)peek())){ seenDigit = true; getc(); } }
            if(peek() == 'e' || peek() == 'E'){
                getc();
                if(peek() == '+' || peek() == '-') getc();
                bool exdig = false;
                while(isdigit((unsigned char)peek())){ exdig = true; getc(); }
                if(!exdig) throw ParseError("Bad number exponent", tok.pos);
            }
            string num = s.substr(st, p - st);
            tok.type = T_NUMBER; tok.text = num; return tok;
        }

        // identifier
        if(isalpha((unsigned char)c) || c == '_'){
            size_t st = p;
            while(isalnum((unsigned char)peek()) || peek() == '_') getc();
            tok.type = T_IDENT; tok.text = s.substr(st, p - st); return tok;
        }

        // unknown
        string err = string("Unknown character: ") + c;
        throw ParseError(err, pos);
    }
};

/* ---------------- Parser ---------------- */
struct Parser {
    Lexer lex;
    Token cur;

    explicit Parser(const string &input): lex(input) {
        cur = lex.next();
    }

    void advance(){ cur = lex.next(); }

    void expect(TokType t){
        if(cur.type != t) throw ParseError(string("Expected token, got: ") + cur.text, cur.pos);
    }

    bool accept(TokType t){
        if(cur.type == t){ advance(); return true; }
        return false;
    }

    Value parseValue(){
        if(cur.type == T_NUMBER){
            double v;
            try { v = stod(cur.text); }
            catch(...) { throw ParseError("Invalid number", cur.pos); }
            advance();
            return Value::makeNumber(v);
        }
        if(cur.type == T_STRING){
            string s = cur.text; advance(); return Value::makeString(s);
        }
        if(cur.type == T_LBRACK){
            advance();
            vector<Value> items;
            if(cur.type != T_RBRACK){
                while(true){
                    items.push_back(parseValue());
                    if(accept(T_COMMA)) continue;
                    break;
                }
            }
            expect(T_RBRACK); advance();
            return Value::makeArray(move(items));
        }
        if(cur.type == T_TABLE){
            advance();
            expect(T_LP); advance();
            map<string, Value> mp;
            if(cur.type != T_RP){
                while(true){
                    if(cur.type != T_IDENT) throw ParseError("Expected identifier as key in table", cur.pos);
                    string key = cur.text; advance();
                    expect(T_ARROW); advance();
                    Value v = parseValue();
                    mp[key] = move(v);
                    if(accept(T_COMMA)) continue;
                    break;
                }
            }
            expect(T_RP); advance();
            return Value::makeObject(move(mp));
        }
        if(cur.type == T_DOT_LP){
            // .(ident)
            advance();
            if(cur.type != T_IDENT) throw ParseError("Expected identifier in .(...)", cur.pos);
            string nm = cur.text; advance();
            expect(T_RP); advance();
            return Value::makeRef(nm);
        }
        throw ParseError("Invalid value start: " + cur.text, cur.pos);
    }

    struct Stmt {
        bool isAssign = false;
        string name;
        Value val; // for assignment: RHS; for compute: name stored in 'name'
        Pos pos;
    };

    vector<Stmt> parseAll(){
        vector<Stmt> res;
        while(cur.type != T_EOF){
            if(cur.type == T_IDENT){
                // assignment: ident <- value ;
                string name = cur.text; Pos p = cur.pos; advance();
                expect(T_ASSIGN); advance();
                Value v = parseValue();
                expect(T_SEMI); advance();
                Stmt s; s.isAssign = true; s.name = name; s.val = move(v); s.pos = p;
                res.push_back(move(s));
            } else if(cur.type == T_DOT_LP){
                // computation: .(ident);
                Pos p = cur.pos;
                Value ref = parseValue(); // will parse .(ident) and return REF
                expect(T_SEMI); advance();
                if(ref.type != Value::REF) throw ParseError("Bad compute statement", p);
                Stmt s; s.isAssign = false; s.name = ref.str; s.pos = p;
                res.push_back(move(s));
            } else {
                throw ParseError("Unexpected token: " + cur.text, cur.pos);
            }
        }
        return res;
    }
};

/* ---------------- Interpreter ---------------- */
struct Interpreter {
    map<string, Value> env;       // declared values (may contain REF inside)
    map<string, Value> computed;  // resolved (final) values

    Value resolve(const Value &v, vector<string> &stack){
        if(v.type == Value::NUMBER || v.type == Value::STRING) return v;
        if(v.type == Value::ARRAY){
            vector<Value> out; out.reserve(v.arr.size());
            for(const auto &it : v.arr){
                out.push_back(resolve(it, stack));
            }
            return Value::makeArray(move(out));
        }
        if(v.type == Value::OBJECT){
            map<string, Value> mp;
            for(const auto &kv : v.obj){
                mp[kv.first] = resolve(kv.second, stack);
            }
            return Value::makeObject(move(mp));
        }
        if(v.type == Value::REF){
            string name = v.str;
            if(computed.count(name)) return computed[name];
            if(find(stack.begin(), stack.end(), name) != stack.end()){
                throw runtime_error("Cycle in constant evaluation involving '" + name + "'");
            }
            if(!env.count(name)) throw runtime_error("Unknown constant referenced: " + name);
            stack.push_back(name);
            Value base = env[name];
            Value resolved = resolve(base, stack);
            stack.pop_back();
            computed[name] = resolved;
            return resolved;
        }
        return Value(); // NIL
    }

    void run(const vector<Parser::Stmt> &prog){
        // collect declarations
        for(const auto &s : prog){
            if(s.isAssign){
                env[s.name] = s.val;
            }
        }
        // compute requested constants in order
        for(const auto &s : prog){
            if(!s.isAssign){
                string name = s.name;
                if(computed.count(name)) continue;
                if(!env.count(name)) throw runtime_error("Compute of unknown constant: " + name);
                vector<string> stack;
                stack.push_back(name);
                Value resolved = resolve(env[name], stack);
                computed[name] = resolved;
            }
        }
        // resolve remaining declared but not explicitly computed constants
        for(const auto &kv : env){
            if(!computed.count(kv.first)){
                vector<string> stack;
                stack.push_back(kv.first);
                computed[kv.first] = resolve(kv.second, stack);
            }
        }
    }
};

/* ---------------- YAML dumper ---------------- */
static string escapeSingleQuoted(const string &s){
    string out;
    out.reserve(s.size() + 4);
    for(char c : s){
        if(c == '\''){ out.push_back('\''); out.push_back('\''); }
        else out.push_back(c);
    }
    return out;
}

static bool isSimpleScalar(const Value &v){
    return v.type == Value::NUMBER || v.type == Value::STRING;
}

// forward
void dumpYAMLRec(const Value &v, ostream &os, int indent = 0);

void dumpYAMLObject(const map<string, Value> &mp, ostream &os, int indent){
    string ind(indent, ' ');
    if(mp.empty()){
        os << "{}";
        return;
    }
    os << "\n";
    for(auto it = mp.begin(); it != mp.end(); ++it){
        os << ind << it->first << ": ";
        const Value &val = it->second;
        if(val.type == Value::ARRAY || val.type == Value::OBJECT){
            // nested -> indent block
            dumpYAMLRec(val, os, indent + 2);
            os << "\n";
        } else {
            dumpYAMLRec(val, os, 0);
            os << "\n";
        }
    }
}

void dumpYAMLArray(const vector<Value> &arr, ostream &os, int indent){
    string ind(indent, ' ');
    if(arr.empty()){
        os << "[]";
        return;
    }
    os << "\n";
    for(size_t i = 0; i < arr.size(); ++i){
        const Value &el = arr[i];
        os << ind << "- ";
        if(el.type == Value::ARRAY || el.type == Value::OBJECT){
            // nested complex element -> newline and nested content
            dumpYAMLRec(el, os, indent + 2);
            os << "\n";
        } else {
            dumpYAMLRec(el, os, 0);
            os << "\n";
        }
    }
}

void dumpYAMLRec(const Value &v, ostream &os, int indent){
    switch(v.type){
        case Value::NUMBER: {
            double x = v.number;
            long long xi = (long long)x;
            if(fabs(x - xi) < 1e-12) os << xi;
            else os << x;
            break;
        }
        case Value::STRING:
            os << "'" << escapeSingleQuoted(v.str) << "'";
            break;
        case Value::ARRAY:
            dumpYAMLArray(v.arr, os, indent);
            break;
        case Value::OBJECT:
            dumpYAMLObject(v.obj, os, indent);
            break;
        case Value::REF:
            // shouldn't appear after resolution; print as string
            os << "'" << escapeSingleQuoted(v.str) << "'";
            break;
        default:
            os << "null";
            break;
    }
}

string toYAML(const map<string, Value> &env){
    // Wrap env into a top-level object and dump
    Value top = Value::makeObject(env);
    ostringstream oss;
    dumpYAMLRec(top, oss, 0);
    oss << "\n";
    return oss.str();
}

/* ---------------- Utilities ---------------- */
static string readAllStdin(){
    ostringstream ss;
    ss << cin.rdbuf();
    return ss.str();
}

/* ---------------- Tests ---------------- */
struct TestCase {
    string name;
    string input;
    string expected_yaml;
};

vector<TestCase> makeTests(){
    vector<TestCase> t;

    // NOTE: because we use std::map, keys are ordered alphabetically.
    // Tests below reflect that ordering.

    // Test 1: servers
    t.push_back({
        "servers",
        "hostnames <- ['web01', 'web02', 'db01'];\n"
        "ports <- [80, 443];\n"
        "db <- table(\n"
        "  host => 'db01',\n"
        "  port => 5432,\n"
        "  replicas => [ 'db01', 'db02' ]\n"
        ");\n"
        ".(db);\n",
        // alphabetical keys: db, hostnames, ports
        "db:\n"
        "  host: 'db01'\n"
        "  port: 5432\n"
        "  replicas:\n"
        "  - 'db01'\n"
        "  - 'db02'\n"
        "hostnames:\n"
        "- 'web01'\n"
        "- 'web02'\n"
        "- 'db01'\n"
        "ports:\n"
        "- 80\n"
        "- 443\n"
        "\n"
    });

    // Test 2: math/simple
    t.push_back({
        "math",
        "pi <- 3.14159;\n"
        "r <- 2;\n"
        "area <- [pi, r];\n"
        ".(area);\n",
        // keys: area, pi, r
        "area:\n"
        "- 3.14159\n"
        "- 2\n"
        "pi: 3.14159\n"
        "r: 2\n"
        "\n"
    });

    // Test 3: product nested
    t.push_back({
        "product",
        "name <- 'Gizmo';\n"
        "tags <- ['sale', 'popular'];\n"
        "specs <- table(weight => '1.2kg', color => 'red');\n"
        "catalog <- table(\n"
        "  product => name,\n"
        "  tags => tags,\n"
        "  specs => specs\n"
        ");\n"
        ".(catalog);\n",
        // keys: catalog, name, specs, tags
        "catalog:\n"
        "  product: 'Gizmo'\n"
        "  specs:\n"
        "    color: 'red'\n"
        "    weight: '1.2kg'\n"
        "  tags:\n"
        "  - 'sale'\n"
        "  - 'popular'\n"
        "name: 'Gizmo'\n"
        "specs:\n"
        "  color: 'red'\n"
        "  weight: '1.2kg'\n"
        "tags:\n"
        "- 'sale'\n"
        "- 'popular'\n"
        "\n"
    });

    return t;
}

bool runTestCase(const TestCase &tc, string &actualOut, string &errorMsg){
    try {
        Parser p(tc.input);
        auto prog = p.parseAll();
        Interpreter I;
        I.run(prog);
        string yaml = toYAML(I.computed);
        actualOut = yaml;
        if(yaml == tc.expected_yaml) return true;
        errorMsg = "Output mismatch";
        return false;
    } catch(ParseError &pe){
        ostringstream os;
        os << "ParseError at " << pe.pos.line << ":" << pe.pos.col << " - " << pe.what();
        errorMsg = os.str();
        return false;
    } catch(exception &e){
        errorMsg = string("Runtime error: ") + e.what();
        return false;
    }
}

/* ---------------- Main ---------------- */
int main(int argc, char **argv){
    ios::sync_with_stdio(false);
    cin.tie(nullptr);

    if(argc >= 2 && string(argv[1]) == "--run-tests"){
        auto tests = makeTests();
        bool all_ok = true;
        for(const auto &tc : tests){
            string actual, err;
            bool ok = runTestCase(tc, actual, err);
            cout << "Test '" << tc.name << "': " << (ok ? "OK" : "FAIL") << "\n";
            if(!ok){
                all_ok = false;
                cout << "Error: " << err << "\n";
                cout << "Expected:\n" << tc.expected_yaml << "\n";
                cout << "Actual:\n" << actual << "\n";
            }
            cout << "-------------------------\n";
        }
        return all_ok ? 0 : 2;
    }

    if(argc < 2){
        cerr << "Usage: conf2yaml <output.yaml>  OR  conf2yaml --run-tests\n";
        return 1;
    }

    string input = readAllStdin();

    try {
        Parser parser(input);
        auto prog = parser.parseAll();
        Interpreter I;
        I.run(prog);
        string yaml = toYAML(I.computed);

        ofstream fout(argv[1]);
        if(!fout){ cerr << "Cannot open output file: " << argv[1] << "\n"; return 1; }
        fout << yaml;
        fout.close();
        cout << "Wrote YAML to " << argv[1] << "\n";
    } catch(ParseError &pe){
        cerr << "Syntax error at " << pe.pos.line << ":" << pe.pos.col << " - " << pe.what() << "\n";
        return 1;
    } catch(exception &e){
        cerr << "Error: " << e.what() << "\n";
        return 1;
    }

    return 0;
}
