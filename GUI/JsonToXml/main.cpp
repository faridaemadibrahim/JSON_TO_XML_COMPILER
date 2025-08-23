#include <iostream>
#include <fstream>
#include <regex>
#include <vector>
#include <map>
#include <set>
#include <string>
#include <sstream>
#include <algorithm>
#include <stack>
using namespace std;

bool validtokens = true;
// Scanner
struct Transition{
    string curstate;
    char alpha;
    string nextstate;
};
class Scannar{
    private:
    vector<string> states;
    vector<char> alphabet;
    vector<string> finals;
    string start_state,error_state,current_state,previous_state;
    vector<Transition> transition;
    map<string,string> tokens;

    public:
    // Constructor
    Scannar(string stat,string alph,string trans,string tok){
        // Open files
        ifstream instates(stat),inalphabet(alph),intransition(trans),intekens(tok);
        string line;

        // Read all states
        if(getline(instates,line)){
            stringstream ss(line);
            string state;
            while (getline(ss, state, ',')) {
                states.push_back(state);
            }
        }
        // Read start state
        if (getline(instates, start_state));
        // Read final states
        if (getline(instates, line)){
            stringstream ss(line);
            string state;
            while (getline(ss, state, ',')) {
                finals.push_back(state);
            }
        }
        // Read error state
        if (getline(instates, error_state));
        // Read alphabet
        if(getline(inalphabet,line)){
            stringstream ss(line);
            char symbol;
            while (ss >> symbol) {
                alphabet.push_back(symbol);
            }
        }

        // Read transitions
        while (getline(intransition, line)) {
            stringstream ss(line);
            string cur, next;
            char input;
            ss >> cur >> input >> next;
            transition.push_back({cur, input, next});
        }

        // Read tokens
        while(getline(intekens,line)){
            stringstream ss(line);
            string key, value;
            ss >> key >> value;
            tokens[key] = value;
        }
        instates.close();
        inalphabet.close();
        intransition.close();
        intekens.close();
    }
    // Scannar start
    void scan(string infile,string outfile){
        ifstream in(infile);
        ofstream out(outfile);
        current_state=start_state;
        char c;
        string token="",next_state;
        bool rollback = false;
        while(rollback || in>>c){
            if(rollback){
               rollback = false;
            }
            previous_state=current_state;
            next_state=getstate(previous_state,c);
            if(next_state != error_state){
                current_state=next_state;
                token+=c;
            } else {
                rollback = true;
                if(find(finals.begin(), finals.end(), previous_state)!=finals.end()){
                    if(tokens.count(previous_state)){
                        out<<tokens[previous_state]<<" "<<token<<endl;
                    } else {
                        out<<c<<" error unknown token!"<<endl;
                        validtokens=false;
                        return;
                    }
                } else {
                    out<<c<<" error unknown token!"<<endl;
                    validtokens=false;
                    return;
                }
                token="";
                current_state=start_state;
            }

        }
        if (!token.empty()) {
            if (find(finals.begin(), finals.end(), current_state) != finals.end()) {
                if (tokens.count(current_state)) {
                    out << token << " " << tokens[current_state] << endl;
                } else {
                    out << token << " error unknown token!" << endl;
                    validtokens=false;
                    return;
                }
            } else {
                out << token << " error unknown token!" << endl;
                validtokens=false;
                return;
            }
        }
        in.close();
        out.close();
    }
    // Get next state based on input
    string getstate(string state,char input){
        for (const auto& trans : transition) {
            if (trans.curstate == state && trans.alpha == input) {
                return trans.nextstate;
            }
        }
        return error_state;
    }
};

// create first and follow files
map<string, vector<vector<string>>> grammarr;
map<string, set<string>> firstSets, followSets;
string startSymbol;
bool isNonTerminal(const string &symbol) {
    return isupper(symbol[0]);
}
void readGrammar(const string &filename) {
    ifstream file(filename);
    string line;
    int lineCount = 0;

    while (getline(file, line)) {
        lineCount++;
        if (lineCount <= 3 || line.empty()) continue;
        size_t tabPos = line.find('\t');
        if (tabPos == string::npos) continue;

        string lhs = line.substr(0, tabPos);
        lhs.erase(remove(lhs.begin(), lhs.end(), ' '), lhs.end());

        if (startSymbol.empty()) startSymbol = lhs;

        string rhs = line.substr(tabPos + 1);
        istringstream prodStream(rhs);
        string prod;
        while (getline(prodStream, prod, '|')) {
            istringstream symbolStream(prod);
            vector<string> production;
            string symbol;
            while (symbolStream >> symbol) {
                production.push_back(symbol);
            }
            grammarr[lhs].push_back(production);
        }
    }
}
set<string> first(const string &symbol);
set<string> first(const vector<string> &symbols) {
    set<string> result;
    for (const string &symbol : symbols) {
        set<string> temp = first(symbol);
        result.insert(temp.begin(), temp.end());
        if (temp.find("e") == temp.end()) break;
        else if (symbol == symbols.back()) result.insert("e");
    }
    return result;
}
set<string> first(const string &symbol) {
    if (!isNonTerminal(symbol)) return {symbol};

    if (!firstSets[symbol].empty()) return firstSets[symbol];

    for (const auto &prod : grammarr[symbol]) {
        set<string> temp = first(prod);
        firstSets[symbol].insert(temp.begin(), temp.end());
    }

    return firstSets[symbol];
}
void computeFirst() {
    for (const auto &entry : grammarr) {
        const string &nonTerminal = entry.first;
        first(nonTerminal);
    }
}
void computeFollow() {
    followSets[startSymbol].insert("$");

    bool updated = true;
    while (updated) {
        updated = false;

        for (const auto &rule : grammarr) {
            const string &head = rule.first;

            for (const auto &prod : rule.second) {
                for (size_t i = 0; i < prod.size(); ++i) {
                    const string &B = prod[i];
                    if (!isNonTerminal(B)) continue;

                    if (i + 1 < prod.size()) {
                        vector<string> beta(prod.begin() + i + 1, prod.end());
                        set<string> firstBeta = first(beta);

                        size_t before = followSets[B].size();
                        for (const string &sym : firstBeta) {
                            if (sym != "e") followSets[B].insert(sym);
                        }

                        if (firstBeta.count("e")) {
                            followSets[B].insert(followSets[head].begin(), followSets[head].end());
                        }

                        if (followSets[B].size() > before) updated = true;
                    } else {
                        size_t before = followSets[B].size();
                        followSets[B].insert(followSets[head].begin(), followSets[head].end());
                        if (followSets[B].size() > before) updated = true;
                    }
                }
            }
        }
    }
}
void writeSetToFile(const string &filename, const map<string, set<string>> &sets, const string &label) {
    ofstream out(filename);
    for (const auto &entry : sets) {
        out << entry.first << " ";
        for (const auto &sym : entry.second) {
            out << sym << " ";
        }
        out << endl;
    }
}

// parsing table
struct Grammar {
    vector<string> terminals;
    vector<string> nonterminals;
    string startsymbol;
    map<string, vector<string>> production_rules;
};
struct Predictive_table {
    string nonterminal;
    string first;
    string rule;
};
class ParsingTable {
private:
    map<string, vector<string>> first;
    map<string, vector<string>> follow;
    Grammar grammar;
    vector<Predictive_table> predictive_table;

public:
    ParsingTable(string fst, string flo, string grm) {
        cout << "Creating object..." << endl;
        read_first(fst);
        for (const auto& [nonterminal, symbols] : first) {
            cout << "First of " << nonterminal << ": ";
            for (const string& sym : symbols) cout << sym << " ";
            cout << endl;
        }

        read_follow(flo);
        for (const auto& [nonterminal, symbols] : follow) {
            cout << "Follow of " << nonterminal << ": ";
            for (const string& sym : symbols) cout << sym << " ";
            cout << endl;
        }

        read_grammar(grm);
        for (const auto& [nonterminal, symbols] : grammar.production_rules) {
            cout << "rule of " << nonterminal << ": ";
            for (const string& sym : symbols) cout << sym << " ";
            cout << endl;
        }
    }

    void read_first(string fst) {
        ifstream infirst(fst);
        if (!infirst) {
            cerr << "Error opening first.txt!" << endl;
            return;
        }

        string line;
        while (getline(infirst, line)) {
            stringstream s(line);
            string nonterminal;
            s >> nonterminal;
            string symbol;
            vector<string> symbols;
            while (s>>symbol) {
                symbols.push_back(remove_spaces(symbol));
            }
            first[remove_spaces(nonterminal)] = symbols;
        }
        infirst.close();
    }

    void read_follow(string flo) {
        ifstream infollow(flo);
        if (!infollow) {
            cerr << "Error opening follow.txt!" << endl;
            return;
        }

        string line;
        while (getline(infollow, line)) {
            stringstream s(line);
            string nonterminal;
            s >> nonterminal;
            string symbol;
            vector<string> symbols;
            while (s>>symbol) {
                symbols.push_back(remove_spaces(symbol));
            }
            follow[remove_spaces(nonterminal)] = symbols;
        }
        infollow.close();
    }

    void read_grammar(string grm) {
        ifstream ingrammar(grm);
        if (!ingrammar) {
            cerr << "Error opening grammar.txt!" << endl;
            return;
        }

        string line;
        if (getline(ingrammar, line)) {
            stringstream s(line);
            string terminal;
            while (s>>terminal) {
                grammar.terminals.push_back(remove_spaces(terminal));
            }
        }

        if (getline(ingrammar, line)) {
            stringstream s(line);
            string nonterminal;
            while (s>>nonterminal) {
                grammar.nonterminals.push_back(remove_spaces(nonterminal));
            }
        }

        if (getline(ingrammar, line)) {
            grammar.startsymbol = remove_spaces(line);
        }

        while (getline(ingrammar, line)) {
            stringstream s(line);
            string nonterminal;
            s >> nonterminal;
            string rule;
            vector<string> rules;
            while (getline(s, rule, '|')) {
                rules.push_back(trim(rule));
            }
            grammar.production_rules[remove_spaces(nonterminal)] = rules;
        }
        ingrammar.close();
    }

    void build_parsing_table(string output) {
        ofstream predfile(output);
        if (!predfile) {
            cerr << "Error opening output file!" << endl;
            return;
        }
        cout << "Starting to build parsing table..." << endl;

        for (const auto& [nonterminal, rules] : grammar.production_rules) {
            for (const string& rule : rules) {
                vector<string> symbols = split_rule(rule);
                if (symbols.empty()) {
                    continue;
                }

                string symbol = symbols[0];
                if (find(grammar.terminals.begin(), grammar.terminals.end(), symbol) != grammar.terminals.end()) {
                    predictive_table.push_back({ nonterminal, symbol, rule });
                    cout << "Building entry for: " << nonterminal << " -> " << rule << endl;
                }
                else if (find(grammar.nonterminals.begin(), grammar.nonterminals.end(), symbol) != grammar.nonterminals.end()) {
                    for (const string& fst : first[symbol]) {
                        if (fst != "e") {
                            predictive_table.push_back({ nonterminal, fst, rule });
                            cout << "Building entry for: " << nonterminal << " -> " << rule << endl;
                        }
                        else {
                            for (const string& flo : follow[symbol]) {
                                predictive_table.push_back({ nonterminal, flo, rule });
                                cout << "Building entry for: " << nonterminal << " -> " << rule << endl;
                            }
                        }
                    }
                }
                else if (symbol == "e") {
                    for (const string& flo : follow[nonterminal]) {
                        predictive_table.push_back({ nonterminal, flo, rule });
                        cout << "Building entry for: " << nonterminal << " -> " << rule << endl;
                    }
                }
            }
        }
        predfile << grammar.startsymbol << endl;
        for (const auto& entry : predictive_table) {
            predfile << entry.nonterminal << " " << entry.first << "\t" << entry.rule << endl;
            cout << "Writing: " << entry.nonterminal << "," << entry.first << "\t" << entry.rule << endl;
        }

        cout << "Writing to file completed." << endl;
        predfile.close();
    }

    vector<string> split_rule(const string& rule) {
        stringstream ss(rule);
        string sym;
        vector<string> result;
        while (ss >> sym) result.push_back(remove_spaces(sym));
        return result;
    }

    string remove_spaces(const string& str) {
        string result = "";
        for (char c : str) {
            if (c != ' ') result += c;
        }
        return result;
    }

    string trim(const string& str) {
        size_t first = str.find_first_not_of(" \t");
        if (first == string::npos)
            return "";

        size_t last = str.find_last_not_of(" \t");
        return str.substr(first, last - first + 1);
    }
};


// ll1 parser
vector<string> readTokens(const string& filename) {
    vector<string> tokens;
    ifstream tokenFile(filename);
    string line;

    while (getline(tokenFile, line)) {

        stringstream ss(line);
        string type;
        ss >> type;
        tokens.push_back(type);
    }

    tokens.push_back("$");

    tokenFile.close();
    return tokens;
}

map<string, map<string, vector<string>>> parsingTable;
set<string> nonTerminalsSet;
set<string> terminalsSet;

// Load parsing table from file
void loadParsingTable(const string &filename) {
    ifstream PTFile(filename);
    if (!PTFile.is_open()) {
        cerr << "Error: cannot open parsing table file\n";
        return;
    }

    string line;
    while (getline(PTFile, line)) {

        stringstream ss(line);
        string nonTerminal, lookahead;
        ss >> nonTerminal >> lookahead;


        nonTerminalsSet.insert(nonTerminal);
        terminalsSet.insert(lookahead);

        vector<string> production;
        string symbol;
        while (ss >> symbol) {
            if (symbol == "e") continue; 
            production.push_back(symbol);

            if (isupper(symbol[0]))  
                nonTerminalsSet.insert(symbol);   
            else  
                terminalsSet.insert(symbol);
        }

        parsingTable[nonTerminal][lookahead] = production;
    }

    PTFile.close();
}

bool parse(vector<string> &tokens ,map<string, map<string, vector<string>>> parsingTable)
{
    stack<string> st;
    st.push("$");
    st.push("Json");

    int i = 0; 
    string lookahead = tokens[i];

    bool valid=false;
    

    while(!st.empty())
    {
        string top =st.top();
        st.pop();
        if(top=="$")
        {
            if(lookahead=="$")
            {
                valid = true;
                break;
            }
            else
            {
                cout << "Error: extra input after $: " << lookahead << endl;
                valid = false;
                break;
            }
            
        }

        if(terminalsSet.count(top))
        {
            if(lookahead==top)
            {
                i++;
                lookahead=tokens[i];
            }
            else
            {
                cout << "Error: expected " << top << " but found " << lookahead << endl;
                valid = false;
                break;
            }
        }
        else if (parsingTable.count(top) && parsingTable.at(top).count(lookahead))
        {
            
            vector<string> rule = parsingTable.at(top).at(lookahead);
            for (int j = rule.size() - 1; j >= 0; j--) {
                if (rule[j] != "e") { 
                    st.push(rule[j]);
                }
            }
        }
        else {
            cout << "Error: no rule for " << top << " with lookahead " << lookahead << endl;
            valid = false;
            break;
        }



    }
    
    return valid;
}



// JSON file to XML file
string indent(int level) {
    return string(level * 2, ' ');
}
string trim(const string& s) {
    size_t start = s.find_first_not_of(" \t\r\n");
    size_t end = s.find_last_not_of(" \t\r\n");
    if (start == string::npos || end == string::npos) return "";
    return s.substr(start, end - start + 1);
}
string parseJSONtoXML(stringstream& ss, int level = 0, const string& currentTag = "root");
string parseValue(stringstream& ss, int level, const string& tag);
string parseString(stringstream& ss) {
    string result;
    char ch;
    while (ss.get(ch)) {
        if (ch == '"') break;
        result += ch;
    }
    return result;
}
string parseObject(stringstream& ss, int level, const string& tag) {
    string xml = indent(level) + "<" + tag + ">\n";
    string key, value;
    char ch;

    while (ss >> ch) {
        if (ch == '"') {
            key = parseString(ss);

            // skip colon
            while (ss >> ch && ch != ':');

            xml += parseValue(ss, level + 1, key);
        } else if (ch == '}') {
            break;
        }
    }

    xml += indent(level) + "</" + tag + ">\n";
    return xml;
}
string parseArray(stringstream& ss, int level, const string& tag) {
    string xml;
    char ch;

    while (ss >> ch) {
        if (ch == ']') break;
        ss.putback(ch);
        xml += parseValue(ss, level, tag);

        ss >> ch;
        if (ch != ',' && ch != ']') ss.putback(ch);
        if (ch == ']') break;
    }

    return xml;
}
string parseValue(stringstream& ss, int level, const string& tag) {
    char ch;
    while (ss >> ch) {
        if (ch == '"') {
            string val = parseString(ss);
            return indent(level) + "<" + tag + ">" + val + "</" + tag + ">\n";
        } else if (isdigit(ch) || ch == '-' || ch == '+') {
            string num(1, ch);
            while (ss.peek() != EOF && (isdigit(ss.peek()) || ss.peek() == '.')) {
                num += ss.get();
            }
            return indent(level) + "<" + tag + ">" + num + "</" + tag + ">\n";
        } else if (ch == 't') { // true
            ss.ignore(3);
            return indent(level) + "<" + tag + ">true</" + tag + ">\n";
        } else if (ch == 'f') { // false
            ss.ignore(4);
            return indent(level) + "<" + tag + ">false</" + tag + ">\n";
        } else if (ch == 'n') { // null
            ss.ignore(3);
            return indent(level) + "<" + tag + "/>\n";
        } else if (ch == '{') {
            return parseObject(ss, level, tag);
        } else if (ch == '[') {
            return parseArray(ss, level, tag);
        }
    }
    return "";
}
string parseJSONtoXML(stringstream& ss, int level, const string& currentTag) {
    string xml;
    char ch;

    while (ss >> ch) {
        if (ch == '{') {
            xml += parseObject(ss, level, currentTag);
        } else if (ch == '[') {
            xml += parseArray(ss, level, currentTag);
        }
    }
    return xml;
}



int main() {
    Scannar scanner("states.txt", "ahphabet.txt", "transition.txt", "tokens.txt");
    scanner.scan("json.txt", "scanner_output.txt");
    cout << "Scanning complete. Check scanner_output.txt" << endl;


    readGrammar("grammar.txt");
    computeFirst();
    computeFollow();
    writeSetToFile("first.txt", firstSets, "firsts");
    writeSetToFile("follow.txt", followSets, "follows");
    cout << "FIRST and FOLLOW sets written to first.txt and follow.txt." << endl;

    ParsingTable tab1("first.txt", "follow.txt", "grammar.txt");
    tab1.build_parsing_table("parse_table.txt");
    cout << "parsing table is done!" << endl;
    cout<<"\n\n\n";

    
    if (validtokens)
    {
        cout<<"Valid tokens "<<endl;

        vector<string> tokens= readTokens("scanner_output.txt");
        loadParsingTable("parse_table.txt");
        bool result=parse(tokens,parsingTable);
        
        cout<<".............";
        if(result)
        {
            cout<<"ACCEPTED  Json code by ll1 parser\n";
            ifstream input("json.txt");
            if (!input)
            {
                cerr << " Error: input.json not found\n";
                return 1;
            }
            
            stringstream buffer;
            buffer << input.rdbuf();
            input.close();
            
            string xml = parseJSONtoXML(buffer, 0, "root");
            
            cout << xml;
            
            ofstream output("xml.txt");
            output << xml;
            output.close();
        }
        else
        {
            // cout<<"REJECTED Json code";
            ofstream output("xml.txt");
            output << "REJECTED Json code";
            output.close();
        }
    }
    else
     {
            ofstream output("xml.txt");
            output << "INVALID TOKENS";
            output.close();
        // cout<<"INVALID TOKENS"<<endl;
     }
     
    return 0;
}