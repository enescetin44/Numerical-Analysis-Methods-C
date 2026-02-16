#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <math.h>

#define e 2.7182818284
#define p 3.1415926535

typedef struct parser_t {
    char* tokens;
    int tokensayisi;
    int pozisyon;
} parser_t;

typedef struct parse_tree
 {
    char type;
    double value;
    struct parse_tree* left;
    struct parse_tree* right;
} parse_tree;

#define VALID_TOKENS "+-*/^_0123456789()?elogarcsitnx"
#define MAX_FONK_UZUNLUK 100

double variable = 0;

char* tokenize(char*);
parse_tree* parse(char*,double);
double hesapla(parse_tree*,double);
void free_parse_tree(parse_tree*);
parse_tree* create_parse_tree(char, double, parse_tree*, parse_tree*);
parse_tree* parse_add_statement(parser_t*,double);
parse_tree* parse_mult_statement(parser_t*,double);
parse_tree* parsepowstatement(parser_t*,double);
parse_tree* parse_log_statement(parser_t*,double);
parse_tree* parse_atomic_statement(parser_t*,double);
parse_tree* parse_number(parser_t*,double);
parse_tree* parse_function_statement(parser_t*,double);
char* tokenize(char* in) {
    char* tokens = malloc(sizeof(char) * MAX_FONK_UZUNLUK);
    int token_pozisyon = 0;
    int in_len = strlen(in);
    int dot_encountered = 0;
    int prev_is_digit = 0;
    int i;
	i=0;
    while(i<in_len) {
        if (in[i] =='-'&& (i == 0||in[i - 1]=='+'||in[i - 1]=='-'||in[i - 1]=='*'||in[i - 1]=='/'||in[i - 1]=='('||in[i - 1]=='^')) {
            tokens[token_pozisyon] = '0';
            token_pozisyon++;
            tokens[token_pozisyon] = in[i];
            token_pozisyon++;
            prev_is_digit = 0;
            dot_encountered = 0;
        }
        else if (strchr("0123456789", in[i])) {
            tokens[token_pozisyon] = in[i];
            token_pozisyon++;
            prev_is_digit = 1;
        }
        else if (in[i] == '.') {
            if (!dot_encountered && prev_is_digit==1) {
            	prev_is_digit = 0;
            	dot_encountered = 1;
                tokens[token_pozisyon] = in[i];
                token_pozisyon++;
            } else {
                fprintf(stderr, "\nInvalid input, multiple dots in number (i:%d, in[i]:%c)\n", i, in[i]);
                return NULL;
            }
        }
        else if (strchr(VALID_TOKENS, in[i])) {
        	dot_encountered = 0;
            prev_is_digit = 0;
            tokens[token_pozisyon] = in[i];
            token_pozisyon++;
        }
        else {
            fprintf(stderr, "\nInvalid input (i:%d, in[i]:%c)\n", i, in[i]);
            return NULL;
        }
        i++;
    }
    tokens[token_pozisyon] = '\0';
    return tokens;
}




parse_tree* parse(char* tokens,double variable) {
    parser_t* parser= malloc(sizeof(parser_t));
    parser->tokens = tokens;
    parser->tokensayisi = strlen(tokens);
    parser->pozisyon = 0;
    parse_tree* statement = parse_add_statement(parser,variable);
    free(parser->tokens);
    free(parser);
    return statement;
}

double hesapla(parse_tree* expr, double variable) {
    if (expr->type == 'n')
        return expr->value; // sayý ise direkt kendini döndürüyor

    double left = expr->left ? hesapla(expr->left, variable) : 0; // NULL kontrolü
    double right = expr->right ? hesapla(expr->right, variable) : 0;

    if (expr->type == '+') {
        return left + right;
    } else if (expr->type == '-') {
        return left - right;
    } else if (expr->type == '*') {
        return left * right;
    } else if (expr->type == '/') {
        if (right != 0) {
            return left / right;
        } else {
            fprintf(stderr, "MATH ERROR: Sifira bolme\n");
            exit(1);
        }
    } else if (expr->type == '^') {
        return pow(left, right);
    } else if (expr->type == 'l') {
        if (right > 0 && left > 1) {
            return log(right) / log(left);
        } else {
            fprintf(stderr, "MATH ERROR: gecersiz logaritma\n");
            exit(1);
        }
    } else if (expr->type == 'a') {
        if (right >= -1 && right <= 1) {
            return asin(right);
        } else {
            fprintf(stderr, "MATH ERROR: gecersiz arcsin girisi\n");
            exit(1);
        }
    } else if (expr->type == 'b') {
        if (right >= -1 && right <= 1) {
            return acos(right);
        } else {
            fprintf(stderr, "MATH ERROR: gecersiz arccos girisi\n");
            exit(1);
        }
    } else if (expr->type == 'c') {
        return atan(right);
    } else if (expr->type == 'd') {
        return atan(1.0 / right);
    } else if (expr->type == 'e') {
        if (fabs(right) >= 1) {
            return acos(1.0 / right);
        } else {
            fprintf(stderr, "MATH ERROR: gecersiz arcsec girisi\n");
            exit(1);
        }
    } else if (expr->type == 'f') {
        if (fabs(right) >= 1) {
            return asin(1.0 / right);
        } else {
            fprintf(stderr, "MATH ERROR: gecersiz arccsc girisi\n");
            exit(1);
        }
    } else if (expr->type == 'g') {
        return sin(right);
    } else if (expr->type == 'h') {
        return cos(right);
    } else if (expr->type == 'i') {
        if (fmod(right, p) != p/2) {
            return tan(right);
        } else {
            fprintf(stderr, "MATH ERROR: Invalid tan input\n");
            exit(1);
        }
    } else if (expr->type == 'j') {
        if (fmod(right, p) != 0) {
            return 1.0 / tan(right);
        } else {
            fprintf(stderr, "MATH ERROR: gecersiz tan girisi\n");
            exit(1);
        }
    } else if (expr->type == 'k') {
        if (fmod(right, p) != p / 2) {
            return 1.0 / cos(right);
        } else {
            fprintf(stderr, "MATH ERROR: gecersiz sec girisi\n");
            exit(1);
        }
    } else if (expr->type == 'm') {
        if (fmod(right, p) != 0) {
            return 1.0 / sin(right * M_PI / 180);
        } else {
            fprintf(stderr, "MATH ERROR: gecersiz csc girisi\n");
            exit(1);
        }
    } else {
        fprintf(stderr, "MATH ERROR: Bilinmeyen ifade tipi\n");
        exit(1);
    }
    return 0;
}
parse_tree* parse_add_statement(parser_t* parser,double variable) {
    int negatif = 0;
    if (parser->tokens[parser->pozisyon] == '-') {
        negatif = 1;
        parser->pozisyon++;// sayýnýn baþýndaki - iþaretinin negatiflik iþareti mi yoksa çýkarma iþlemi mi olduðunu belirler.
    }
    parse_tree* expr = parse_mult_statement(parser,variable);
    if (negatif) {
        parse_tree* zero_expr = create_parse_tree('n', 0, NULL, NULL);
        expr = create_parse_tree('-', 0, zero_expr, expr);
    }
    while (parser->pozisyon < parser->tokensayisi &&
            (parser->tokens[parser->pozisyon] == '+' || parser->tokens[parser->pozisyon] == '-')) {
        char type = parser->tokens[parser->pozisyon];
        parser->pozisyon++;
        parse_tree* right_expr = parse_mult_statement(parser,variable);// kodun bu kýsmýnda da çarpma iþlemi ve bölme iþlemi daha öncelikli olduðu için saða çarpma iþlemini attým.
        expr = create_parse_tree(type, 0, expr, right_expr);
    }
    return expr; 
}
parse_tree* parse_mult_statement(parser_t* parser,double variable) {
    parse_tree* expr = parsepowstatement(parser,variable);
    while (parser->pozisyon < parser->tokensayisi &&
            (parser->tokens[parser->pozisyon] == '*' || parser->tokens[parser->pozisyon] == '/')) {
        char type = parser->tokens[parser->pozisyon];
        parser->pozisyon++;
        parse_tree* right_expr = parsepowstatement(parser,variable); // kodun bu kýsmýnda üs alma iþlemi çarpmadan ve bölmeden öncelikli olduðu için üs alma iþlemini saða atýyoruz
        expr = create_parse_tree(type, 0, expr, right_expr);
    }
    return expr;
}
parse_tree* parsepowstatement(parser_t* parser,double variable) {
    parse_tree* expr = parse_log_statement(parser,variable);
    while (parser->pozisyon < parser->tokensayisi &&
            (parser->tokens[parser->pozisyon] == '^')) {
        char type = parser->tokens[parser->pozisyon];
        parser->pozisyon++;
        parse_tree* right_expr = parse_log_statement(parser,variable); // logaritma iþlemi üs alma iþleminden öncelikli olduðu için logaritmayý saða attým
        expr = create_parse_tree(type, 0, expr, right_expr);
    }
    return expr;
}
int match_token(parser_t* parser, const char* str) {
    int len = strlen(str);// bu fonksiyonun amacý sayý ve bazý sabitler dýþýnda bie þeyle karþýlaþtýðýnda bunu tutmasý sonuçta log_ sin gibi fonksiyonlarý anlamam lazým
    int i;
    for (i = 0; i < len; ++i) {
        if (parser->tokens[parser->pozisyon + i] != str[i]) {
            return 0;
        }
    }
    parser->pozisyon += len;
    return 1;
}
parse_tree* parse_log_statement(parser_t* parser,double variable) {
    if (match_token(parser, "log_")) {
        parse_tree* base_expr;
        if (parser->tokens[parser->pozisyon] == '(') {// burada paranteze göre kontrol etmemin sebebi tabana iþlemli bir ifade yazýlýrsa doðru bir þekilde ayýrt edebilmek için
            parser->pozisyon++;
            base_expr = parse_add_statement(parser, variable);
            if (parser->tokens[parser->pozisyon] == ')') {
                parser->pozisyon++;
            } else {
                fprintf(stderr, "Invalid input: expected ')'\n");
                exit(1);
            }
        } else {
            fprintf(stderr, "Invalid input: expected '('\n");
            exit(1);
        }
        if (parser->tokens[parser->pozisyon] == '(') {
            parser->pozisyon++;
            parse_tree* inner_expr = parse_add_statement(parser, variable);// burada sayýlarý ve iþlemleri kontrol ediyor iþlem önceliðine göre saðdakileri önce okuyacak
            if (parser->tokens[parser->pozisyon] == ')') {
                parser->pozisyon++;
                return create_parse_tree('l', 0, base_expr, inner_expr);
            } else {
                fprintf(stderr, "Invalid input: expected ')'\n");
                exit(1);
            }
        } else {
            fprintf(stderr, "Invalid input: expected '('\n");
            exit(1);
        }
    } else {
        return parse_function_statement(parser, variable); // eðer ki buradaki hiçbiri deðilse trigonometrik fonksiyon vardýr içinde o yüzden trigonometrik fonksiyonu kontrol ediyor trigonometrik fonksiyonda da parantez içinde yazýlanlarý kontrol eder bu sayede her iþlemi almýþ olur
    }
}
parse_tree* parse_function_statement(parser_t* parser,double variable) {
    if (match_token(parser, "arccos(")) {
        parse_tree* inner_expr = parse_add_statement(parser,variable);
        if (parser->tokens[parser->pozisyon] == ')') {
            parser->pozisyon++;
            return create_parse_tree('b', 0, NULL, inner_expr);//ilk index sayesinde hangi iþlem olduðunu rahatça anlayabiliyoruz
        } else {
            fprintf(stderr, "Invalid input: expected ')'\n");
            exit(1);
        }
    } else if (match_token(parser, "arctan(")) {
        parse_tree* inner_expr = parse_add_statement(parser,variable);
        if (parser->tokens[parser->pozisyon] == ')') {
            parser->pozisyon++;
            return create_parse_tree('d', 0, NULL, inner_expr);
        } else {
            fprintf(stderr, "Invalid input: expected ')'\n");
            exit(1);
        }
    } else if (match_token(parser, "arcsec(")) {
        parse_tree* inner_expr = parse_add_statement(parser,variable);
        if (parser->tokens[parser->pozisyon] == ')') {
            parser->pozisyon++;
            return create_parse_tree('f', 0, NULL, inner_expr);
        } else {
            fprintf(stderr, "Invalid input: expected ')'\n");
            exit(1);
        }
    } else if (match_token(parser, "arcsin(")) {
        parse_tree* inner_expr = parse_add_statement(parser,variable);
        if (parser->tokens[parser->pozisyon] == ')') {
            parser->pozisyon++;
            return create_parse_tree('a', 0, NULL, inner_expr);
        } else {
            fprintf(stderr, "Invalid input: expected ')'\n");
            exit(1);
        }
    } else if (match_token(parser, "cos(")) {
        parse_tree* inner_expr = parse_add_statement(parser,variable);
        if (parser->tokens[parser->pozisyon] == ')') {
            parser->pozisyon++;
            return create_parse_tree('h', 0, NULL, inner_expr);
        } else {
            fprintf(stderr, "Invalid input: expected ')'\n");
            exit(1);
        }
    } else if (match_token(parser, "tan(")) {
        parse_tree* inner_expr = parse_add_statement(parser,variable);
        if (parser->tokens[parser->pozisyon] == ')') {
            parser->pozisyon++;
            return create_parse_tree('i', 0, NULL, inner_expr);
        } else {
            fprintf(stderr, "Invalid input: expected ')'\n");
            exit(1);
        }
    } else if (match_token(parser, "sec(")) {
        parse_tree* inner_expr = parse_add_statement(parser,variable);
        if (parser->tokens[parser->pozisyon] == ')') {
            parser->pozisyon++;
            return create_parse_tree('k', 0, NULL, inner_expr);
        } else {
            fprintf(stderr, "Invalid input: expected ')'\n");
            exit(1);
        }
    } else if (match_token(parser, "sin(")) {
        parse_tree* inner_expr = parse_add_statement(parser,variable);
        if (parser->tokens[parser->pozisyon] == ')') {
            parser->pozisyon++;
            return create_parse_tree('g', 0, NULL, inner_expr);}
            else {
            fprintf(stderr, "Invalid input: expected ')'\n");
            exit(1);
        }
    } else {
        return parse_atomic_statement(parser,variable);// burda iþlem olarak hiçbir þey kalmadýysa artýk en öncelikli olan parantezlere geçiyor
    }
}
parse_tree* parse_atomic_statement(parser_t* parser,double variable) {
    parse_tree* expr;
    if (parser->tokens[parser->pozisyon] == '(') {
        parser->pozisyon++;
        expr = parse_add_statement(parser,variable);
        if (parser->tokens[parser->pozisyon] == ')') {
            parser->pozisyon++;
        } else {
            fprintf(stderr, "Invalid input: expected ')'\n");
            exit(1);
        }
    } else {
        expr = parse_number(parser,variable);// bu satýr paranteze sadece sayý girilirse hata vermemesi için
    }
    return expr;
}
parse_tree* parse_number(parser_t* parser, double variable) {
    char number[MAX_FONK_UZUNLUK];
    int numberlen = 0;
    int dot_encountered = 0;
    double value;

    // 'x' deðiþkeni için özel iþlem
    if (parser->tokens[parser->pozisyon] == 'x') {
        value = variable;
        parse_tree* number_expr = create_parse_tree('n', value, NULL, NULL);
        parser->pozisyon++;
        return number_expr;
    }
    // Negatif sayý için iþaret ekle
    if (parser->tokens[parser->pozisyon] == '-') {
        number[numberlen++] = parser->tokens[parser->pozisyon];
        parser->pozisyon++;
    }
    while ((isdigit(parser->tokens[parser->pozisyon]) || parser->tokens[parser->pozisyon] == '.' ||
            parser->tokens[parser->pozisyon] == 'e' || parser->tokens[parser->pozisyon] == '?') &&
           numberlen < MAX_FONK_UZUNLUK && parser->pozisyon < parser->tokensayisi) {

        if (parser->tokens[parser->pozisyon] == '.') {
            if (!dot_encountered) {
                number[numberlen++] = parser->tokens[parser->pozisyon];
                dot_encountered = 1;
            } else {
                fprintf(stderr, "Invalid input, multiple dots in number\n");
                exit(1);
            }
            parser->pozisyon++;
        } else if (parser->tokens[parser->pozisyon] == 'e') {
            value = e;
            parse_tree* number_expr = create_parse_tree('n', value, NULL, NULL);
            parser->pozisyon++;
            return number_expr;
        } else if (parser->tokens[parser->pozisyon] == '?') {
            value = p;
            parse_tree* number_expr = create_parse_tree('n', value, NULL, NULL);
            parser->pozisyon++;
            return number_expr;
        } else {
            number[numberlen++] = parser->tokens[parser->pozisyon];
            parser->pozisyon++;
        }
    }
    number[numberlen] = '\0';
    value = atof(number);
    if (numberlen == 0) {
        fprintf(stderr, "Invalid input, couldn't parse number\n");
        exit(1);
    }
    parse_tree* number_expr = create_parse_tree('n', value, NULL, NULL);
    return number_expr;
}




parse_tree* create_parse_tree(char type, double value, parse_tree* left, parse_tree* right) {
    parse_tree* expr = malloc(sizeof(parse_tree));
    expr->type = type;
    expr->value = value;
    expr->left = left;
    expr->right = right;
    return expr;
}
void free_parse_tree(parse_tree* expr) {
    if (expr) {
        if (expr->left)
            free_parse_tree(expr->left);
        if (expr->right)
            free_parse_tree(expr->right);
        free(expr);
    }
}
double sayisalturev( double variable, double h, char igm, char *in) {
   double sonuc;
    char* tokens = tokenize(in);//parse iþlemi
    parse_tree* statement = parse(tokens, variable);
    double f_x = hesapla(statement, variable);//parse iþlemi bittikten sonra ifadeyi hesaplýyor
    double variable_plus_h = variable + h;
    char* tokens2 = tokenize(in);
    parse_tree* statement2 = parse(tokens2, variable_plus_h);
    double f_x_plus_h = hesapla(statement2,variable_plus_h);
    double variable_minus_h = variable - h;
    char* tokens3 = tokenize(in);
    parse_tree* statement3 = parse(tokens3, variable_minus_h);
    double f_x_minus_h = hesapla(statement3,variable_minus_h);
    // 3 ünü de parse edip sonucu ayrý ayrý tutmazsanýz sürekli 0 sonucuyla karþýlaþýrsýnýz 
    if (igm == 'i') {
        sonuc = (f_x_plus_h - f_x) / h;//ileri farkla türev
    } else if (igm == 'g') {
        sonuc = (f_x - f_x_minus_h) / h;//geri farkla türev
    } else if (igm == 'm') {
        sonuc = (f_x_plus_h - f_x_minus_h) / (2 * h);// merkezi farkla türev
    } else {
        fprintf(stderr, "Invalid method\n");
        exit(1);
    }
    return sonuc;
    free_parse_tree(statement);
    free_parse_tree(statement2);
    free_parse_tree(statement3);
}
double trapez(double limit1, double limit2, int n, char* in)
{
       int i=0;
       double sonuc=0,sonuc1,sonuc2;
       double degisken1 = limit1 + i*(limit2 - limit1)/n;//x0
       double degisken2 = limit1 + (i + 1)*(limit2 - limit1)/n;//x1
       while(degisken2 != limit2)
       {
                       degisken1 = limit1 + i*(limit2 - limit1)/n;
                       char* tokens = tokenize(in);
                       parse_tree* statement = parse(tokens, degisken1);
                       sonuc1 = hesapla(statement, degisken1);
                       degisken2 = limit1 + (i + 1)*(limit2 - limit1)/n;
                       char* tokens2 = tokenize(in);
                       parse_tree* statement2 = parse(tokens2, degisken2);
                       sonuc2 = hesapla(statement2, degisken2);
                       printf("%lf-%lf : %lf-%lf\n",degisken1,degisken2,sonuc1 , sonuc2);
                       sonuc = sonuc + (sonuc1+sonuc2)/2;//trapez formülü
                       free_parse_tree(statement);
                       free_parse_tree(statement2);
                       i++;
       }
       sonuc*= (limit2-limit1)/n;
       return sonuc;
}
double simpson(double limit1, double limit2, int n, char* in, char karar)
{
    if (n % 2 != 0 && karar == 'o') {
        fprintf(stderr, "Simpson's 1/3 rule requires an even number of intervals.\n");
        return 1;
   	}

    else if (n % 3 != 0 && karar == 'l') {
        fprintf(stderr, "Simpson's 3/8 rule requires a number of intervals divisible by 3.\n");
        return 1;
    }
    else{
    double sonuc = 0.0;
    double step = (limit2 - limit1) / n;
    if (karar == 'o') {
        unsigned int i;
        for (i = 0; i < n; i += 2) {
            double degisken1 = limit1 + i * step;//x0
            double degisken2 = limit1 + (i + 1) * step;//x1
            double degisken3 = limit1 + (i + 2) * step;//x2

            char* tokens1 = tokenize(in);
            parse_tree* statement1 = parse(tokens1, degisken1);
            double sonuc1 = hesapla(statement1, degisken1);

            char* tokens2 = tokenize(in);
            parse_tree* statement2 = parse(tokens2, degisken2);
            double sonuc2 = hesapla(statement2, degisken2);

            char* tokens3 = tokenize(in);
            parse_tree* statement3 = parse(tokens3, degisken3);
            double sonuc3 = hesapla(statement3, degisken3);

            printf("%lf-%lf-%lf : %lf-%lf-%lf\n", degisken1, degisken2, degisken3, sonuc1 , sonuc2 , sonuc3);
            sonuc += sonuc1 + 4 * sonuc2 + sonuc3;//bunda da formül y0+4y1+y2

            free_parse_tree(statement1);
            free_parse_tree(statement2);
            free_parse_tree(statement3);
        }
        sonuc *= step / 3;
    } 
	else if (karar == 'l') {
           unsigned int i;
        for (i = 0; i < n; i += 3) {
            double degisken1 = limit1 + i * step;//x0
            double degisken2 = limit1 + (i + 1) * step;//x1
            double degisken3 = limit1 + (i + 2) * step;//x2
            double degisken4 = limit1 + (i + 3) * step;//x3

            char* tokens1 = tokenize(in);
            parse_tree* statement1 = parse(tokens1, degisken1);
            double sonuc1 = hesapla(statement1, degisken1);

            char* tokens2 = tokenize(in);
            parse_tree* statement2 = parse(tokens2, degisken2);
            double sonuc2 = hesapla(statement2, degisken2);

            char* tokens3 = tokenize(in);
            parse_tree* statement3 = parse(tokens3, degisken3);
            double sonuc3 = hesapla(statement3, degisken3);

            char* tokens4 = tokenize(in);
            parse_tree* statement4 = parse(tokens4, degisken4);
            double sonuc4 = hesapla(statement4, degisken4);

            printf("%lf-%lf-%lf-%lf : %lf-%lf-%lf-%lf\n", degisken1, degisken2, degisken3, degisken4, sonuc1 , sonuc2 , sonuc3 , sonuc4);
            sonuc += sonuc1 + 3 * sonuc2 + 3 * sonuc3 + sonuc4;// y0+3y1+3y2+y3

            free_parse_tree(statement1);
            free_parse_tree(statement2);
            free_parse_tree(statement3);
            free_parse_tree(statement4);
            
        }
        sonuc *= 3 * step / 8;
    } else {
        fprintf(stderr, "Invalid method\n");// yanlýþ bir inputa karþý
        exit(1);
    }

    return sonuc;
}}
double bisection(double degisken1, double degisken2, double hatapayi, char* in) {
    double sonuc1, sonuc2, ortalama, sonucOrtalama;
    char* tokens1 = tokenize(in);
    
    parse_tree* statement1 = parse(tokens1, degisken1);
    
    sonuc1 = hesapla(statement1, degisken1);
    
    free_parse_tree(statement1);
    
    

    char* tokens2 = tokenize(in);
    parse_tree* statement2 = parse(tokens2, degisken2);
    
    sonuc2 = hesapla(statement2, degisken2);
    
    free_parse_tree(statement2);
    
    

    if (sonuc1 * sonuc2 > 0) {
        printf("Bu sayilar bisection yontemi icin uygun degil\n");// bisectionda kökü bulabilmek için fx0 ve fx1 in iþaretleri farklý olmalý
        exit(1);
    } else if (sonuc1 * sonuc2 == 0) {// eðer ki ikisinin çarpýmý 0 sa  ikisinin x deðerinden en az biri köktür
        if (sonuc1 == 0) {
            return degisken1;
        } 
		else {
            return degisken2;
        }
    } else {
        int iterasyon = 1;
        int k = 1;
        
        while (fabs(degisken2 - degisken1) > hatapayi) {
            ortalama = (degisken1 + degisken2) / 2.0;
            k*=2;
            char* tokensOrtalama = tokenize(in);
            parse_tree* statementOrtalama = parse(tokensOrtalama, ortalama);
            sonucOrtalama = hesapla(statementOrtalama, ortalama);
            free_parse_tree(statementOrtalama);
            
			
            printf("%d. iterasyon: %lf\n", iterasyon, ortalama);
            iterasyon++;

            if (sonucOrtalama == 0) {
                return ortalama;
            } else if (sonuc1 * sonucOrtalama < 0) {
                degisken2 = ortalama;
                sonuc2 = sonucOrtalama;
            } else {
                degisken1 = ortalama;
                sonuc1 = sonucOrtalama;
            }
        }
        return (degisken1 + degisken2) / 2.0;
    }
}
double regulafalsi(double degisken1, double degisken2, double hatapayi, char* in) {
    double sonuc1, sonuc2, kiris, sonuckiris;
    char* tokens1 = tokenize(in);
    parse_tree* statement1 = parse(tokens1, degisken1);
    sonuc1 = hesapla(statement1, degisken1);
    free_parse_tree(statement1);
    

    char* tokens2 = tokenize(in);
    parse_tree* statement2 = parse(tokens2, degisken2);
    sonuc2 = hesapla(statement2, degisken2);
    free_parse_tree(statement2);
    

    if (sonuc1 * sonuc2 > 0) {
        printf("Bu sayýlar regulafalsi yöntemi için uygun deðil\n");//regulafalside kökü bulabilmek için fx0 ve fx1 in iþaretleri farklý olmalý
        return 1;
    } else if (sonuc1 * sonuc2 == 0) {
        if (sonuc1 == 0) {
            return degisken1;
        } else {
            return degisken2;
        }}
        else {
        int iterasyon = 1;
        int k = 1;
        while (fabs((degisken2 - degisken1) / k) > hatapayi) {
              kiris = (degisken2 * sonuc1 - degisken1 * sonuc2) / (sonuc1 - sonuc2); // slayttaki formülü uyguladým
              k*=2;
              char* tokenskiris = tokenize(in);
            parse_tree* statementkiris = parse(tokenskiris, kiris);
            sonuckiris = hesapla(statementkiris, kiris);
            free_parse_tree(statementkiris);
            
            printf("%d. iterasyon: %lf\n", iterasyon, kiris);
            iterasyon++;
            if (sonuckiris == 0) {
                return kiris;
            } else if (sonuc1 * sonuckiris < 0) {
                degisken2 = kiris;
                sonuc2 = sonuckiris;
            } else {
                degisken1 = kiris;
                sonuc1 = sonuckiris;
            }}}
}
double newtonraphson(double degisken, double hatapayi, char *in) {
    double x = degisken;
    double prev_x = x;
    int iterasyon = 1;
    
    while (iterasyon <= 10) { // ýraksamayý 10 iterasyonla ölçtüm çünkü çok hýzlý yakýnlaþan bir yöntem 10 iterasyonda bulamýyorsa çok çok yüksek ihtimalle ýraksýyordur
        char* tokens = tokenize(in);
        parse_tree* statement = parse(tokens, x);
        double f = hesapla(statement, x);
        free_parse_tree(statement);
        
        double f_derivative = sayisalturev(x, 0.000001,'m', in);
        double x_next = x - (f / f_derivative);
        if (fabs(x_next - prev_x) <= hatapayi) { 
            return prev_x;
        }
        printf("%d. iterasyon: x = %lf, f(x) = %lf\n", iterasyon, x, f);
        prev_x = x;
        x = x_next;
        iterasyon++;
    }
    printf("bu verdiðiniz kök ýraksamaktadýr");
    return x;
}     
double gregorynewtonenterpolasyonu(double h, double variable, int elemansayisi, double sonuckumesi[elemansayisi], double ilkx)
{
       double **ilerifarktablosu = (double**)malloc(elemansayisi * sizeof(double*));
       int i,j;
       for (i = 0; i < elemansayisi; i++) {
       ilerifarktablosu[i] = (double *)malloc((elemansayisi-i) * sizeof(double));}// böyle tanýmlamamýn sebebi bu alanýn bana yetiyor olmasý
       for (i = 0; i < elemansayisi; i++)  {
           ilerifarktablosu[0][i] = sonuckumesi[i];}
       for (i = 1; i < elemansayisi; i++)  {
           for (j = 0; j < elemansayisi - i; j++)  {
               ilerifarktablosu[i][j] = ilerifarktablosu[i-1][j+1] - ilerifarktablosu[i-1][j];}}// ileri fark tablosu oluþturma
       printf("Ileri Farklar Tablosu:\n");
       for (i = 0; i < elemansayisi; i++) {
        for (j = 0; j < elemansayisi - i; j++) {
            printf("%15.5f ", ilerifarktablosu[j][i]);
        }
        printf("\n");
    }
       double sum = ilerifarktablosu[0][0];
       double division = 1;
       for(i = 1; i < elemansayisi; i++)  {
             double multiple = 1;
             division *= (i*h);
             for (j = 0; j < i; j++) {// polinomu yazdýrmak için
                 multiple *= (variable - ilkx - j * h);
                 if (j > 0) printf(" * ");
                 printf("(x - %.5f)", ilkx + j * h);}
                 printf("* %lf ",ilerifarktablosu[i][0]);
                 printf("/ %lf ", division);
                 if(i != elemansayisi -1)
                 {printf(" + ");}
             sum += multiple * ilerifarktablosu[i][0] / division ;}// ileri fark tablosu ayný olana kadar devam edilir normalde ama ztn böyle bir durumda sonraki elemanlarýn hepsi 0 olacaðý için kontrole gerek olmadýðýný düþündüm
             for (i = 0; i < elemansayisi; i++) {
        free(ilerifarktablosu[i]);
    }
    free(ilerifarktablosu);
       return sum;
}
void matrisintersi(int N, double **matris, double **tersmatris) {
    int i, j, k;
    double temp;
    for (i = 0; i < N; i++) {
        for (j = 0; j < N; j++) {
            if (i == j)
                tersmatris[i][j] = 1.0;//birim matris oluþturma
            else
                tersmatris[i][j] = 0.0;
        }
    }
    for (i = 0; i < N; i++) {
        if (matris[i][i] == 0) {
            int pivot_row = -1;
            j = i + 1;
            while (j < N && pivot_row == -1) {
            if (matris[j][i] != 0) {
            pivot_row = j;//pivot elemanlardan biri 0 ise deðiþtirmek lazým yoksa hata verir
            }
            j++;
            }
            if (pivot_row == -1) {
                printf("Bu matrisin tersi alýnamaz!\n");// eðer ki hepsi 0 sa determinant 0 demektir bu da matrisin singüler olduðu ve terslenemediði anlamýna gelir
                return;
            }
            for (k = 0; k < N; k++) {
                temp = matris[i][k];
                matris[i][k] = matris[pivot_row][k];
                matris[pivot_row][k] = temp;
                temp = tersmatris[i][k];
                tersmatris[i][k] = tersmatris[pivot_row][k];//matrisin satýrlarýný deðiþtirme iþlemi
                tersmatris[pivot_row][k] = temp;
            }
        }
        double pivot = matris[i][i];
        for (j = 0; j < N; j++) {
            matris[i][j] /= pivot;
            tersmatris[i][j] /= pivot;//pivotlarý 1 yaptýk ve hepsini bu orana göre böldük
        }
        for (j = 0; j < N; j++) {
            if (j != i) {
                double multiplier = matris[j][i];
                for (k = 0; k < N; k++) {
                    matris[j][k] -= multiplier * matris[i][k];// pivot elemanýn hem üstündeki hem altýndaki elemanlarý 0 ladýk bu sayede bu döngünün sonunda asýl matrisimiz birim matris olarak kalacak
                    tersmatris[j][k] -= multiplier * tersmatris[i][k];
                }
            }
        }
    }
}
void printEquationTemplate(int N) {
    int i, j;
    for (i = 1; i <= N; i++) {//güzel bir görsel olsun diye denklem çözme yöntemlerinde böyle bir þema kullandým hem daha rahat bir þekilde inputlarý girmek mümkün oluyor
        for (j = 1; j <= N; j++) {
            printf("%c%d*x%d", 'a' + (j - 1), i, j);
            if (j < N) {
                printf(" + ");
            }
        }
        printf(" = %c%d*y\n", 'a' + N, i);
    }
}
void printequationsystem(int N, double **katsayilarmatrisi, double *sonucmatrisi) {
    printf("\nGirilen denklemler:\n");
    int i, j;
    for (i = 0; i < N; i++) {
        for (j = 0; j < N; j++) {
            printf("%.3lf*x%d", katsayilarmatrisi[i][j], j + 1);
            if (j < N - 1) {
                printf(" + ");
            }
        }
        printf(" = %.3lf\n", sonucmatrisi[i]);
    }
}
void cholesky(int N,double **katsayi, double *sonucmatrisi,double *degiskenmatrisi){
	int i,j;
	double** lower=(double**)calloc(N,sizeof(double*));
	double** upper=(double**)calloc(N,sizeof(double*));
	for(i=0;i<N;i++){
		lower[i]=(double*)calloc(N,sizeof(double));
		upper[i]=(double*)calloc(N,sizeof(double));
	}
	lower[0][0]=katsayi[0][0];
	upper[0][1]=katsayi[0][1]/katsayi[0][0];
	upper[0][2]=katsayi[0][2]/katsayi[0][0];
	lower[1][0]=katsayi[1][0];
	lower[1][1]=katsayi[1][1]-lower[1][0]*upper[0][1];
	upper[1][2]=(katsayi[1][2]-katsayi[1][0]*katsayi[0][2]/katsayi[0][0])/(katsayi[1][1]-katsayi[1][0]*katsayi[0][1]/katsayi[0][0]);
	lower[2][0]=katsayi[2][0];
	lower[2][1]=katsayi[2][1]-lower[2][0]*upper[0][1];
	lower[2][2]=katsayi[2][2]-lower[2][0]*upper[0][2]-lower[2][1]*upper[1][2];
	upper[0][0]=1;
	upper[1][1]=1;
	upper[2][2]=1;
	printf("Lower Matris:\n");
	for(i=0;i<N;i++){
		for(j=0;j<N;j++){
			printf("%.3lf  ",lower[i][j]);
		}
		printf("\n");
	}
	printf("Upper Matris:\n");
	for(i=0;i<N;i++){
		for(j=0;j<N;j++){
			printf("%.3lf  ",upper[i][j]);
		}
		printf("\n");
	}
	double y1=sonucmatrisi[0]/lower[0][0];
	double y2=(sonucmatrisi[1]-lower[1][0]*y1)/lower[1][1];
	double y3=(sonucmatrisi[2]-lower[2][0]*y1-lower[2][1]*y2)/lower[2][2];
	degiskenmatrisi[2]=y3;
	degiskenmatrisi[1]=y2-y3*upper[1][2];
	degiskenmatrisi[0]=y1-upper[0][1]*degiskenmatrisi[1]-upper[0][2]*y3;
	printf("x1=%.3lf x2=%.3lf x3=%.3lf",degiskenmatrisi[0],degiskenmatrisi[1],degiskenmatrisi[2]);
}

void printMatrix(int N, double **matris) {
    int i,j;
    for (i = 0; i < N; i++) {
        for (j = 0; j < N; j++) {
            printf("%10.4f ", matris[i][j]);
        }
        printf("\n");
    }
} 
void gaussseidel(int N, double **katsayilarmatrisi, double *sonucmatrisi, double *degiskenmatrisi, int iterasyonsayisi)
{
     int i, j, k;
    double *xiterated = (double*)malloc(N * sizeof(double));
    for (i = 0; i < N; i++) {
        xiterated[i] = degiskenmatrisi[i];}
    for (i = 0; i < N; i++) {
        int max_row = i;
        for (k = i + 1; k < N; k++) {
            if (fabs(katsayilarmatrisi[k][i]) > fabs(katsayilarmatrisi[max_row][i])) {
                max_row = k; // köþegensel dominant olan matrislerde gauss seidel daha doðru çalýþýr o yüzden imkanýmýz varsa köþegensel dominant hale getiriyoruz
            }
        }
        if (max_row != i) {
            double temp;
            for (j = 0; j < N; j++) {
                temp = katsayilarmatrisi[i][j];
                katsayilarmatrisi[i][j] = katsayilarmatrisi[max_row][j];//matrisin satýrlarýný deðiþtirme iþlemi
                katsayilarmatrisi[max_row][j] = temp;
            }
            temp = sonucmatrisi[i];
            sonucmatrisi[i] = sonucmatrisi[max_row];
            sonucmatrisi[max_row] = temp;
        }
    }
    for (k = 0; k < iterasyonsayisi; k++) {
        for (i = 0; i < N; i++) {
            double sumiterated = 0.0;
            for (j = 0; j < i; j++) {
                sumiterated += katsayilarmatrisi[i][j] * xiterated[j];// her x deðeri sonucu belirlendiði anda güncellendiði için iterated ve noniterated olarak 2 parçaya ayýrdým biri önceki iterasyondaki parçalarý tutuyor diðeri de yeni itere edilmiþ deðerleri tutuyor
            }// bu sayede önceki deðerlerin iterasyondan geçmiþ x lerle topluyorum sonrakiler daha itere edilmemiþ olduðu için onlarýn önceki iterasyondaki deðerlerini kullanýyorum
            double sumnoniterated = 0.0;
            for (j = i + 1; j < N; j++) {
                sumnoniterated += katsayilarmatrisi[i][j] * degiskenmatrisi[j];
            }
            xiterated[i] = (sonucmatrisi[i] - sumiterated - sumnoniterated) / katsayilarmatrisi[i][i];// bu da denklemde deðiþkeni yalnýz býrakmak için
        }

        for (i = 0; i < N; i++) {
            degiskenmatrisi[i] = xiterated[i];// bu bütün x deðerleri iterasyondan geçtikten sonra bir sonraki iterasyon için eski x deðerlerini güncelliyor
        }

        printf("%d. iterasyon\n", k + 1);
        for (i = 0; i < N; i++) {
            printf("x%d: %.3lf\n", i + 1, degiskenmatrisi[i]);
        }
    }

    free(xiterated);
}   
int main(int argc, char* argv[]) {
	int secim=1;
    while (secim!=0) {
        char in[MAX_FONK_UZUNLUK];
        double variable;
        
		printf("0- Cikis\n");
        printf("1- Bisection\n");
        printf("2- Regula-Falsi\n");
        printf("3- Newton-Raphson\n");
        printf("4- Matrisin Tersi\n");
        printf("5- Cholesky\n");
        printf("6- Gauss Seidal\n");
        printf("7- Sayisal Turev\n");
        printf("8- Trapez\n");
        printf("9- Simpson\n");
        printf("10- Gregory Newton Enterpolasyonu\n");
        printf("Secim Yapiniz: ");
        scanf("%d", &secim);

        if(secim == 1)
        {
             double degisken1,degisken2,hatapayi;
             printf("Fonksiyonu giriniz: ");
             scanf(" %[^\n]", in);
             printf("Alt degeri giriniz : ");
             scanf("%lf",&degisken1);
             printf("Ust degeri giriniz: ");
             scanf("%lf",&degisken2);
             printf("Hata payini giriniz: ");
             scanf("%lf",&hatapayi);
             double sonuc = bisection(degisken1,degisken2,hatapayi,in);
             printf("--------------------------------------------\n");
        }
        else if(secim == 2)
        {
             double degisken1,degisken2,hatapayi;
             printf("Fonksiyonu giriniz: ");
             scanf(" %[^\n]", in);
             printf("Alt degeri giriniz : ");
             scanf("%lf",&degisken1);
             printf("Ust degeri giriniz: ");
             scanf("%lf",&degisken2);
             printf("Hata payini giriniz: ");
             scanf("%lf",&hatapayi);
             double sonuc = regulafalsi(degisken1,degisken2,hatapayi,in);
             printf("--------------------------------------------\n");
        }
        else if(secim == 3)
        {
             double degisken,hatapayi;
             printf("Fonksiyonu giriniz: ");
             scanf(" %[^\n]", in);
             printf("Degiskeni giriniz: ");
             scanf("%lf",&degisken);
             printf("Hata payini giriniz: ");
             scanf("%lf",&hatapayi);
             double sonuc = newtonraphson(degisken,hatapayi,in);
             printf("--------------------------------------------\n");
        }
        else if(secim == 4)
		{
    		int N;
    		int i,j;
    		printf("Boyutu giriniz: ");
    		scanf("%d", &N);
    		double **matris = (double**)malloc(N * sizeof(double*));
    		double **tersmatris = (double**)malloc(N * sizeof(double*));
   			 for (i = 0; i < N; i++){
        		matris[i] = (double*)malloc(N * sizeof(double));
        		tersmatris[i] = (double*)malloc(N * sizeof(double));
    		}
    		for (i = 0; i < N; i++){
        		for (j = 0; j < N; j++){
            		printf("Matrisin [%d,%d] elemanini giriniz:: ", i + 1, j + 1);
            		scanf("%lf", &matris[i][j]);
        		}
    		}
    		printf("Baslangic Matrisi:\n");
    		printMatrix(N, matris);
    		for (i = 0; i < N; i++) {
        		for (j = 0; j < N; j++) {
            		tersmatris[i][j] = (i == j) ? 1 : 0;
        		}
    		}
    		matrisintersi(N,matris,tersmatris);
    		printf("\nTers Matris:\n");
    		printMatrix(N, tersmatris);
		}
		else if(secim == 5)
		{
     		int N;
     		int i,j;
     		N=3;
     		double **katsayilarmatrisi = (double**)malloc(N * sizeof(double*));
     		for (i = 0; i < N; i++) {
        		katsayilarmatrisi[i] = (double*)malloc(N * sizeof(double));
			}
     		double *sonucmatrisi = (double*)malloc(N * sizeof(double));
    		double *degiskenmatrisi = (double*)malloc(N * sizeof(double));
     		printEquationTemplate(N);
     		for (i = 0; i < N; i++) {
        		for (j = 0; j < N; j++) {
            		printf("%c%d: ", 'a' + j, i + 1);
            		scanf("%lf", &katsayilarmatrisi[i][j]);
        		}
        		printf("%c%d: ", 'a' + N, i + 1);
        		scanf("%lf", &sonucmatrisi[i]);
    		}
    		printequationsystem(N, katsayilarmatrisi, sonucmatrisi);
    		cholesky(N,katsayilarmatrisi,sonucmatrisi,degiskenmatrisi);
    		printf("\n--------------------------------------------\n");
		}
		else if(secim == 6)
		{
     		int N;
        	int i, j, iterasyonsayisi;
        	printf("Degisken sayisini giriniz: ");
        	scanf("%d", &N);
        	double **katsayilarmatrisi = (double**)malloc(N * sizeof(double*));
        	for (i = 0; i < N; i++){
            	katsayilarmatrisi[i] = (double*)malloc(N * sizeof(double));
        	}
        	double *sonucmatrisi = (double*)malloc(N * sizeof(double));
        	double *degiskenmatrisi = (double*)malloc(N * sizeof(double));
        	printEquationTemplate(N);
        	for (i = 0; i < N; i++) {
            	for (j = 0; j < N; j++) {
                	printf("%c%d: ", 'a' + j, i + 1);
                	scanf("%lf", &katsayilarmatrisi[i][j]);
            	}
            	printf("%c%d: ", 'a' + N, i + 1);
            	scanf("%lf", &sonucmatrisi[i]);
        	}
        	printequationsystem(N, katsayilarmatrisi, sonucmatrisi);

        	for (i = 0; i < N; i++) {
            	printf("%c%d: ", 'x', i + 1);
            	scanf("%lf", &degiskenmatrisi[i]);
       		}
        	printf("Iterasyon sayisini giriniz: ");
        	scanf("%d", &iterasyonsayisi);
        	gaussseidel(N, katsayilarmatrisi, sonucmatrisi, degiskenmatrisi, iterasyonsayisi);
        	for (i = 0; i < N; i++) {
            	free(katsayilarmatrisi[i]);
        	}
        	free(katsayilarmatrisi);
        	free(sonucmatrisi);
        	free(degiskenmatrisi); 
		}
        else if (secim == 7) {
            printf("Fonksiyonu giriniz: ");
            scanf(" %[^\n]", in);
            printf("x in degerini giriniz: ");
            scanf("%lf", &variable);
            printf("Ileri fark icin: i\n");
            printf("Geri fark icin: g\n");
            printf("Merkezi fark icin: m\n");
            char igm;
            printf("Secim yapiniz ");
            scanf(" %c", &igm);
            printf("h degerini giriniz: ");
            double h;
            scanf("%lf", &h);

            double sonuc = sayisalturev(variable, h, igm, in);
            if (igm == 'i')
                printf("islem: (f(%lf)-f(%lf))/%lf\n  sonuc: %lf\n", variable + h, variable, h, sonuc);
            else if (igm == 'g')
                printf("islem: (f(%lf)-f(%lf))/%lf\n  sonuc: %lf\n", variable, variable - h, h, sonuc);
            else if (igm == 'm')
                printf("islem: (f(%lf)-f(%lf))/%lf\n  sonuc: %lf\n", variable + h, variable - h, 2 * h, sonuc);
        } 
		else if (secim == 8) {
            double limit1, limit2;
            int n;
            printf("Fonksiyonu giriniz: ");
            scanf(" %[^\n]", in);
            printf("Integral sinirlari:\n");
            printf("Alt sinir: ");
            scanf("%lf", &limit1);
            printf("Ust sinir: ");
            scanf("%lf", &limit2);
            printf("Parca  sayisi: ");
            scanf("%d", &n);
            double sonuc = trapez(limit1, limit2, n, in);
            printf("Sonuc: %lf\n", sonuc);
        } 
		else if (secim == 9) {
            double limit1, limit2;
            int n;
            char karar;
            printf("Fonksiyonu giriniz: ");
            scanf(" %[^\n]", in);
            printf("Integral sinirlari:\n");
            printf("Alt sinir: ");
            scanf("%lf", &limit1);
            printf("Ust sinir: ");
            scanf("%lf", &limit2);
            printf("Parca sayisi: ");
            scanf("%d", &n);
            printf("Simpson 1/3 icin o\n");
            printf("Simpson 3/8 icin l\n");
            printf("Secim yapiniz: ");
            scanf(" %c", &karar);

            double sonuc = simpson(limit1, limit2, n, in, karar);
            printf("sonuc: %lf\n", sonuc);
        }
        else if (secim == 10){
            double variable, h, ilkx;
            int i, elemansayisi;
            printf("Eleman sayisini giriniz: ");
            scanf("%d", &elemansayisi);
            printf("Kucuk degeri giriniz: ");
            scanf("%lf", &ilkx);
            printf("Artis miktari giriniz: ");
            scanf("%lf", &h);
            printf("x degerini giriniz: ");
            scanf("%lf", &variable);
            double *sonuckumesi = (double *)malloc(elemansayisi * sizeof(double));
            for (i = 0; i < elemansayisi; i++) {
                printf("%d. elemanin sonucunu giriniz: ", i + 1);
                scanf("%lf", &sonuckumesi[i]);
            }
			double sonuc = gregorynewtonenterpolasyonu(h, variable, elemansayisi, sonuckumesi, ilkx);
            printf("\nSonuc: %lf\n", sonuc);
            free(sonuckumesi);  
          }
          else{
          	printf("HATALI SECIM,LUTFEN 1-10 ARASINDA DEGER GIRINIZ:\n");
		  }
    }
    return 0;
}
