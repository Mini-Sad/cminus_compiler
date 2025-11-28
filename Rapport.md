# Rapport du Projet ASCO 2024-2025
## Analyseur syntaxique et sémantique pour C-

**TADILI Mohamed - YAHAYA ABDOU	Abdoul Kader Saad**

**Novembre 2025**

---

## Question 1 : Types de données pour la syntaxe abstraite

### Choix de représentation

Pour représenter la syntaxe abstraite de C-, j'ai défini les types suivants dans `ast.ml` :

**Types C-** : J'ai séparé le type de base (`void`, `char`, `int`, `float`, `double`) des modificateurs (`signed`, `unsigned`, `short`, `long`) et du niveau de pointeur. Un type complet est représenté par un enregistrement :

```ocaml
type ctype = {
  modifs: modificateur list;
  base: type_base;
  pointeur: int;   (* 0 = pas pointeur, 1 = *, 2 = ** etc *)
}
```

J'ai choisi un entier pour le niveau de pointeur plutôt qu'un type récursif car cela simplifie la comparaison et évite des récursions inutiles.

**Expressions** : Le type `expr` couvre tous les cas demandés : constantes, identificateurs, appels de fonction, accès tableau, `sizeof`, déréférencement, adresse, cast, négation, opérations binaires et affectations.

**Instructions** : J'ai choisi de ne pas considérer `for` et `do-while` comme du sucre syntaxique car cela complique inutilement le parser. Le type `instr` les représente directement :

```ocaml
type instr =
  | Expression of expr | Vide
  | Bloc of declaration list * instr list
  | Retour of expr
  | Si of expr * instr * instr option  (* option pour le else *)
  | TantQue of expr * instr
  | Faire of instr * expr
  | Pour of expr option * expr option * expr option * instr
```

Les trois expressions du `for` sont optionnelles (`expr option`) car on peut écrire `for(;;)`.

**Programme** : Un fichier C- est une liste de déclarations globales ou de fonctions :

```ocaml
type global = DeclGlobale of declaration | DefFonction of fonction
type programme = global list
```

---

## Question 2 : Analyseur lexical et syntaxique

### Analyseur lexical (`lexer.mll`)

Les principales expressions régulières définies sont :

- **Identificateurs** : `(lettre | '_') (lettre | chiffre | '_')*`
- **Entiers décimaux** : `['1'-'9'] chiffre*` (commence par non-zéro)
- **Entiers octaux** : `'0' ['0'-'7']*`
- **Entiers hexadécimaux** : `'0' ['x' 'X'] ['0'-'9' 'a'-'f' 'A'-'F']+`
- **Flottants** : partie entière + point + partie décimale + exposant optionnel

**Problème rencontré** : Les mots-clés comme `int` étaient reconnus comme identificateurs. 
**Solution** : Placer les règles des mots-clés avant celle des identificateurs dans le lexer.

**Problème rencontré** : Les opérateurs `+=` étaient reconnus comme `+` puis `=`.
**Solution** : Placer les opérateurs à deux caractères avant ceux à un caractère.

**Commentaires** : 
- Ligne : `"//" [^ '\n']*`
- Multi-lignes : `"/*" ([^ '*'] | '*' [^ '/'])* "*/"`
- Directives `#` ignorées : `'#' [^ '\n']*`

### Analyseur syntaxique (`parser.mly`)

**Priorités des opérateurs** (du plus faible au plus fort) :

```
%right EGAL PLUS_EQ MOINS_EQ MULT_EQ DIV_EQ MOD_EQ   (* affectations *)
%left OU                                             (* || *)
%left ET                                             (* && *)
%left EGAL_EGAL DIFF                                 (* == != *)
%left INF SUP INF_EQ SUP_EQ                          (* < > <= >= *)
%left PLUS MOINS                                     (* + - *)
%left MULT DIV MOD                                   (* * / % *)
%right NON DEREF ADDR CAST                           (* ! * & (cast) *)
%left CROG                                           (* [] *)
```

**Problème du dangling else** : Dans `if (a) if (b) x; else y;`, le `else` doit s'associer au `if` le plus proche.
**Solution** : Utiliser `%nonassoc SINON` et `%nonassoc ELSE` avec `%prec SINON` pour le `if` sans `else`.

**Concaténation de chaînes** : Le sujet demande que `"abc" "def"` soit concaténé. J'ai ajouté des règles dans le parser pour gérer 2 ou 3 chaînes consécutives.

**Opérateurs unaires + et -** : J'ai ajouté des règles `MOINS expr` et `PLUS expr` pour les constantes signées.

---

## Question 3 : Vérification des portées (`check_scope`)

### Structure de l'environnement

L'environnement est une liste de tables de hachage, chaque table représentant une portée :

```ocaml
type env = (string, unit) Hashtbl.t list
```

- Entrée dans un bloc → ajout d'une nouvelle table en tête
- Sortie d'un bloc → suppression de la table de tête
- Recherche → parcours de la tête vers la queue (portée locale vers globale)

### Algorithme

1. **Premier passage** : Collecter toutes les déclarations globales et noms de fonctions
2. **Second passage** : Vérifier le corps de chaque fonction

Le double passage permet d'appeler une fonction définie plus loin dans le fichier.

**Vérifications effectuées** :
- Chaque identificateur utilisé doit être déclaré
- Pas de redéclaration dans la même portée
- Le masquage (variable locale avec même nom qu'une globale) est autorisé

---

## Question 4 : Vérification des types (`check_types`)

### Simplification des types

Comme demandé, après l'analyse syntaxique, je ne considère que trois types de base :

```ocaml
type type_simple = TEntier | TFlottant | TVoid | TPointeur of type_simple
```

La conversion regroupe `char` et `int` en `TEntier`, `float` et `double` en `TFlottant`.

### Règles de typage implémentées

Conformément au sujet :

- **Opérations arithmétiques** (`+ - * /`) : même type des deux côtés (entier ou flottant), retourne ce type
- **Modulo** (`%`) : entier des deux côtés uniquement, retourne entier
- **Comparaisons** (`< > <= >= == !=`) : même type des deux côtés, retourne entier
- **Opérateurs logiques** (`&& ||`) : entier des deux côtés, retourne entier
- **Affectations** (`= += -= *= /= %=`) : même type des deux côtés, retourne ce type
- **Accès tableau** (`e1[e2]`) : `e1` doit être de type `t*`, `e2` entier, retourne `t`
- **Déréférencement** (`*e`) : `e` doit être un pointeur `t*`, retourne `t`
- **Adresse** (`&e`) : retourne `t*` si `e` est de type `t`

**Pas de conversion implicite** : `int` et `float` sont incompatibles sans cast explicite.

**Comparaison de pointeurs** : Deux types pointeurs sont égaux ssi ils pointent vers le même type (comparaison récursive).

---

## Compilation et utilisation

```bash
make clean
make
./cminus <fichier.c>
```

Le programme affiche les étapes de l'analyse et le programme reconnu si tout est correct, ou un message d'erreur (lexicale, syntaxique, portée ou type) sinon.

---

## Problèmes techniques et solutions

| Problème | Solution |
|----------|----------|
| Mots-clés reconnus comme identificateurs | Placer les règles des mots-clés avant `ident` |
| `+=` reconnu comme `+` puis `=` | Placer les opérateurs longs avant les courts |
| Dangling else | Utiliser `%prec SINON` et priorités `%nonassoc` |
| Commentaires `/* */` avec `*` dedans | Expression `([^ '*'] | '*' [^ '/'])*` |
| Appel de fonction définie plus loin | Double passage sur le programme |
| Comparaison de `int**` avec `int**` | Fonction récursive `types_egaux` |
