* MODELE 2x2x2 AVEC TAXE A L'IMPORTATION



SET I SECTEURS
/
AGR AGRICULTURE
IND INDUSTRIE
/
;

ALIAS(I,J);

PARAMETER

* PARAMETRES

A(I)             Coeff d'echelle de la fonction de production
ALPHA(I)         Parametre de la fonction de production
BETHAC(I)        Ponderation indice de prix
B(I)             Propension marginale a consommer le bien i
CMIN(I)          Consommation minimale du bien i

* VARIABLES INITIALES

CO(I)            Consommation en bien i
CMO              Consommation totale des menages
EO               Taux de change numeraire
LSO              Offre de travail
KSO(I)           Offre de facteur specifique
PWO(I)           Prix mondiaux
EXO(I)           Exportations nettes
KO(I)            Demande initiale de facteur specifique
LO(I)            Demande initiale de travail
PCO(I)           Prix du bien i
PIBO             PIB initial
PINDEXO          Niveau general des prix initial
RO(I)            Taux de remuneration du facteur specifique
UO               Utilite sociale initiale
XSO(I)           Production initiale du secteur i
YMO              Revenu initial des menages
TO               Recettes fiscales initiales
GO               Transfert public initial
TXMO             Taxe a l'importation initiale
YR0              Revenu residuel initial
WO               Taux de salaire initial
;

* DONNEES DE BASE

TABLE DP(*,I)
              AGR      IND
XSO           1000     1000
RKO            200      750
EXO            500     -500
LO             800      750
KSO            500      750
;

* INITIALISATION DES PRIX ET VARIABLES EXOGENES

WO          = 1 ;
EO          = 1 ;
TXMO        = 0.5 ;

PWO(I)      = 1 ;

PCO("AGR")  = EO*PWO("AGR") ;
PCO("IND")  = EO*PWO("IND")*(1+TXMO) ;

* CALCUL DES VARIABLES INITIALES

XSO(I)      = DP("XSO",I) ;
KSO(I)      = DP("KSO",I) ;
KO(I)       = KSO(I) ;
EXO(I)      = DP("EXO",I) ;
LO(I)       = DP("LO",I) ;

CO(I)       = XSO(I) - EXO(I) ;

CMO         = SUM(I,CO(I)*PCO(I)) ;
LSO         = SUM(I,LO(I)) ;
RO(I)       = DP("RKO",I)/KO(I) ;

TO          = TXMO*EO*PWO("IND")*(-EXO("IND")) ;
GO          = TO ;

YMO         = WO*LSO + SUM(I,RO(I)*KO(I)) + GO ;

* CALCUL DES PARAMETRES DE LA FONCTION DE PRODUCTION

ALPHA(I)    = (WO*LO(I))/(PCO(I)*XSO(I)) ;

A(I)        = XSO(I)/((LO(I)**ALPHA(I))*(KO(I)**(1-ALPHA(I)))) ;

PIBO        = SUM(I,PCO(I)*XSO(I)) ;

* CALCUL DES PARAMETRES DE LA FONCTION DE CONSOMMATION

CMIN("AGR") = 250 ;
CMIN("IND") = 500 ;

YR0         = YMO - SUM(I,PCO(I)*CMIN(I)) ;

B(I)        = (PCO(I)*(CO(I)-CMIN(I))) / YR0 ;

UO          = ((CO("AGR")-CMIN("AGR"))**B("AGR"))
             *((CO("IND")-CMIN("IND"))**B("IND")) ;

* PONDERATION DE L'INDICE DE PRIX

BETHAC(I)   = CO(I)/SUM(J,CO(J)) ;

PINDEXO     = SUM(I,BETHAC(I)*PCO(I)) ;

VARIABLE

* VARIABLES ENDOGENES

C(I)            Consommation en bien i
CM              Consommation totale des menages
EX(I)           Exportations nettes
K(I)            Demande de facteur capital
L(I)            Demande de travail
PC(I)           Prix du bien i
PIB             PIB
PINDEX          Niveau general des prix
R(I)            Taux de remuneration du facteur capital
T               Recettes fiscales
G               Transfert public
U               Utilite sociale
XS(I)           Production du secteur i
YM              Revenu des menages
W               Taux de salaire
TXM             Taxe a l'importation
E               Taux de change
LS              Offre de travail
KS(I)           Offre de facteur capital fixee
PW(I)           Prix mondiaux

* VARIABLES DE VERIFICATION ET OBJECTIF

OMEGA           Variable objectif
WALRAS          Variable de verification
;

EQUATIONS

PRODU(I)        FONCTION DE PRODUCTION
DEML(I)         DEMANDE DE TRAVAIL
REMK(I)         REMUNERATION DU FACTEUR CAPITAL
EQK(I)          EGALITE ENTRE DEMANDE ET OFFRE CAPITAL
REVM            REVENU DES MENAGES
RECETTE         RECETTES FISCALES
BUDGETG         BUDGET PUBLIC
CONSM           CONSOMMATION TOTALE DES MENAGES
CONSB(I)        CONSOMMATION DES MENAGES PAR TYPE DE BIEN
UTIL            CALCUL DU NIVEAU D'UTILITE
PRIXVA          PRIX INTERIEUR AGRICULTURE
PRIXVI          PRIX INTERIEUR INDUSTRIE
EQBYS(I)        EQUILIBRE SUR LE MARCHE DES BIENS ET SERVICES
EQBP            EQUILIBRE EXTERIEUR
PIBRUT          CALCUL DU PIB
INFLAT          NIVEAU GENERAL DES PRIX
EQLS            EQUILIBRE SUR LE MARCHE DU TRAVAIL
OBJ             FONCTION OBJECTIF
;

PRODU(I)..
XS(I) =E= A(I)*((L(I)**ALPHA(I))*(K(I)**(1-ALPHA(I)))) ;

DEML(I)..
L(I) =E= ALPHA(I)*PC(I)*XS(I)/W ;

REMK(I)..
R(I) =E= (1-ALPHA(I))*PC(I)*XS(I)/K(I) ;

EQK(I)..
K(I) =E= KS(I) ;

REVM..
YM =E= W*LS + SUM(I,R(I)*K(I)) + G ;

RECETTE..
T =E= TXM*E*PW("IND")*(-EX("IND")) ;

BUDGETG..
G =E= T ;

CONSM..
CM =E= YM ;

CONSB(I)..
PC(I)*C(I) =E= PC(I)*CMIN(I) + B(I)*(CM - SUM(J,PC(J)*CMIN(J))) ;

UTIL..
U =E= ((C("AGR")-CMIN("AGR"))**B("AGR"))
      *((C("IND")-CMIN("IND"))**B("IND")) ;

PRIXVA..
PC("AGR") =E= PW("AGR")*E ;

PRIXVI..
PC("IND") =E= PW("IND")*E*(1+TXM) ;

EQBP..
SUM(I,PW(I)*EX(I)) =E= WALRAS ;

EQBYS(I)..
XS(I) =E= C(I) + EX(I) ;

PIBRUT..
PIB =E= SUM(I,PC(I)*XS(I)) ;

INFLAT..
PINDEX =E= SUM(I,BETHAC(I)*PC(I)) ;

EQLS..
LS =E= SUM(I,L(I)) ;

OBJ..
OMEGA =E= 1000 ;

* INITIALISATION DES VARIABLES ENDOGENES

C.L(I)        = CO(I) ;
CM.L          = CMO ;
EX.L(I)       = EXO(I) ;
K.L(I)        = KO(I) ;
L.L(I)        = LO(I) ;
PC.L(I)       = PCO(I) ;
PIB.L         = PIBO ;
PINDEX.L      = PINDEXO ;
R.L(I)        = RO(I) ;
T.L           = TO ;
G.L           = GO ;
U.L           = UO ;
XS.L(I)       = XSO(I) ;
YM.L          = YMO ;
W.L           = WO ;
TXM.L         = TXMO ;
E.L           = EO ;
LS.L          = LSO ;
KS.L(I)       = KSO(I) ;
PW.L(I)       = PWO(I) ;
OMEGA.L       = 1000 ;
WALRAS.L      = 0 ;

* BOUCLAGE DU MODELE

KS.FX(I)      = KSO(I) ;
PW.FX(I)      = PWO(I) ;
E.FX          = EO ;

* SCENARIO DE SIMULATION : HAUSSE DE LA TAXE A L'IMPORTATION

TXM.FX        = 0.7 ;
LS.FX         = LSO ;

MODEL STEP1 /ALL/ ;

SOLVE STEP1 USING NLP MAXIMIZING OMEGA ;

SET LIG1
/
LS
E
txm
Y
G
K
T
U
W
WALRAS
/
;

SET LIG2
/
KS
LS
PW
C
ES
L
P
R
XS
/
;
SET COL
/
INI
SIM
TXVAR
/
;

PARAMETER
RES1(LIG1,COL)
RES2(LIG2,I,COL)
;

RES1("LS","INI")     = LSO ;
RES1("E","INI")      = EO ;
RES1("txm","INI")    = TXMO ;
RES1("Y","INI")      = YMO ;
RES1("G","INI")      = GO ;
RES1("K","INI")      = SUM(I,KSO(I)) ;
RES1("T","INI")      = TO ;
RES1("U","INI")      = UO ;
RES1("W","INI")      = WO ;
RES1("WALRAS","INI") = 0 ;

RES1("LS","SIM")     = LS.L ;
RES1("E","SIM")      = E.L ;
RES1("txm","SIM")    = TXM.L ;
RES1("Y","SIM")      = YM.L ;
RES1("G","SIM")      = G.L ;
RES1("K","SIM")      = SUM(I,KS.L(I)) ;
RES1("T","SIM")      = T.L ;
RES1("U","SIM")      = U.L ;
RES1("W","SIM")      = W.L ;
RES1("WALRAS","SIM") = WALRAS.L ;

RES1("LS","TXVAR")  = (LS.L-LSO)/LSO ;
RES1("E","TXVAR")   = (E.L-EO)/EO ;
RES1("txm","TXVAR") = (TXM.L-TXMO)/TXMO ;
RES1("Y","TXVAR")   = (YM.L-YMO)/YMO ;
RES1("G","TXVAR")   = (G.L-GO)/GO ;
RES1("K","TXVAR")   = 0 ;
RES1("T","TXVAR")   = (T.L-TO)/TO ;
RES1("U","TXVAR")   = (U.L-UO)/UO ;
RES1("W","TXVAR")   = (W.L-WO)/WO ;

RES2("KS",I,"INI") = KSO(I) ;
RES2("PW",I,"INI") = PWO(I) ;
RES2("C",I,"INI")  = CO(I) ;
RES2("ES",I,"INI") = EXO(I) ;   
RES2("L",I,"INI")  = LO(I) ;
RES2("P",I,"INI")  = PCO(I) ;
RES2("R",I,"INI")  = RO(I) ;
RES2("XS",I,"INI") = XSO(I) ;   
RES2("LS",I,"INI") = LSO ;

RES2("KS",I,"SIM") = KS.L(I) ;
RES2("PW",I,"SIM") = PW.L(I) ;
RES2("C",I,"SIM")  = C.L(I) ;
RES2("ES",I,"SIM") = EX.L(I) ;  
RES2("L",I,"SIM")  = L.L(I) ;
RES2("P",I,"SIM")  = PC.L(I) ;
RES2("R",I,"SIM")  = R.L(I) ;
RES2("XS",I,"SIM") = XS.L(I) ;  
RES2("LS",I,"SIM") = LS.L ;

RES2("KS",I,"TXVAR") = (KS.L(I)-KSO(I))/KSO(I) ;
RES2("PW",I,"TXVAR") = (PW.L(I)-PWO(I))/PWO(I) ;
RES2("C",I,"TXVAR")  = (C.L(I)-CO(I))/CO(I) ;
RES2("ES",I,"TXVAR") = (EX.L(I)-EXO(I))/EXO(I) ;  
RES2("L",I,"TXVAR")  = (L.L(I)-LO(I))/LO(I) ;
RES2("P",I,"TXVAR")  = (PC.L(I)-PCO(I))/PCO(I) ;
RES2("R",I,"TXVAR")  = (R.L(I)-RO(I))/RO(I) ;
RES2("XS",I,"TXVAR") = (XS.L(I)-XSO(I))/XSO(I) ;  
RES2("LS",I,"TXVAR") = (LS.L-LSO)/LSO ;

DISPLAY
A,
ALPHA,
BETHAC,
B,
CMIN,
C.L,
CM.L,
LS.L,
PW.L,
EX.L,
K.L,
L.L,
PC.L,
PIB.L,
PINDEX.L,
R.L,
T.L,
G.L,
U.L,
XS.L,
YM.L,
W.L,
TXM.L,
WALRAS.L,
RES1,
RES2
;