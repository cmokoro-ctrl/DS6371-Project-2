/* Semester Project */


proc import
	datafile="/home/u64313784/sasuser.v94/train.csv"
	out=work.traindata
	dbms=csv
	replace;
	getnames=yes; /* Use first row as variable names */
	guessingrows=max; /*examine all the rows before determining the data type
	of each variable, rather than relying on a small sample of the dataset. */
run;


proc import
	datafile="/home/u64313784/sasuser.v94/test.csv"
	out=work.testdata
	dbms=csv
	replace;
	getnames=yes; /* Use first row as variable names */
	guessingrows=max; /*examine all the rows before determining the data type
	of each variable, rather than relying on a small sample of the dataset. */
run;

data work.testdata;
    set work.testdata;
    SalePrice = .;
;

DATA work.testdata;
    SET work.testdata (RENAME=(
        GarageArea   = GarageArea_old
        BsmtFinSF1   = BsmtFinSF1_old
        BsmtFinSF2   = BsmtFinSF2_old
        BsmtUnfSF    = BsmtUnfSF_old
        TotalBsmtSF  = TotalBsmtSF_old
        BsmtFullBath = BsmtFullBath_old
        BsmtHalfBath = BsmtHalfBath_old
        GarageCars   = GarageCars_old
    ));

    GarageArea   = INPUT(GarageArea_old, ?? BEST32.);
    BsmtFinSF1   = INPUT(BsmtFinSF1_old, ?? BEST32.);
    BsmtFinSF2   = INPUT(BsmtFinSF2_old, ?? BEST32.);
    BsmtUnfSF    = INPUT(BsmtUnfSF_old, ?? BEST32.);
    TotalBsmtSF  = INPUT(TotalBsmtSF_old, ?? BEST32.);
    BsmtFullBath = INPUT(BsmtFullBath_old, ?? BEST32.);
    BsmtHalfBath = INPUT(BsmtHalfBath_old, ?? BEST32.);
    GarageCars   = INPUT(GarageCars_old, ?? BEST32.);

    DROP GarageArea_old BsmtFinSF1_old BsmtFinSF2_old
         BsmtUnfSF_old TotalBsmtSF_old BsmtFullBath_old
         BsmtHalfBath_old GarageCars_old;
RUN;


/* objective 1 - start */
data train_clean;
    set work.traindata;
	LogSalePrice = log(SalePrice);
	LogGrLivArea = log(GrLivArea);
run;

/* objective 3 - start */

data train_custom;
    set train_clean;

    LogSalePrice = log(SalePrice);
    LogGrLivArea = log(GrLivArea);
    LogLotArea = log(LotArea);

    HouseAge = YrSold - YearBuilt;
    RemodelAge = YrSold - YearRemodAdd;

    TotalSF = TotalBsmtSF + GrLivArea;
    TotalBath = FullBath + 0.5*HalfBath
                + BsmtFullBath + 0.5*BsmtHalfBath;

    /* TotalPorchSF = OpenPorchSF + EnclosedPorch */
                  /* + ThreeSsnPorch + ScreenPorch; */
run;

proc means data=train_custom n nmiss min max;
    var _numeric_;
run;

data test_clean;
    set work.testdata;
	LogSalePrice = log(SalePrice);
	LogGrLivArea = log(GrLivArea);
run;

/* objective 3 - start */

data test_custom;
    set test_clean;

    LogSalePrice = log(SalePrice);
    LogGrLivArea = log(GrLivArea);
    LogLotArea = log(LotArea);

    HouseAge = YrSold - YearBuilt;
    RemodelAge = YrSold - YearRemodAdd;

    TotalSF = TotalBsmtSF + GrLivArea;
    TotalBath = FullBath + 0.5*HalfBath
                + BsmtFullBath + 0.5*BsmtHalfBath;

    /* TotalPorchSF = OpenPorchSF + EnclosedPorch */
                  /* + ThreeSsnPorch + ScreenPorch; */
run;

PROC UNIVARIATE DATA=train_custom;
    VAR _NUMERIC_;
    HISTOGRAM / NORMAL;
RUN;

PROC CORR DATA=train_custom
    PLOTS=MATRIX(HISTOGRAM NVAR=ALL);
    VAR _NUMERIC_;
RUN;

proc sgscatter data=train_custom;
	matrix LogSalePrice LogGrLivArea LogLotArea OverallQual OverallCond
	HouseAge RemodelAge TotalSF TotalBath GrLivArea TotalBsmtSF
	GarageCars GarageArea FullBath HalfBath Fireplaces BedroomAbvGr
	KitchenAbvGr;
run;

proc sgscatter data=train_custom;
    plot LogSalePrice*(LogGrLivArea OverallQual HouseAge GarageCars)
         / columns=3 loess;
run;

proc corr data=train_custom pearson;
    var _numeric_;
run;

proc corr data=train_custom pearson;
    with LogSalePrice;
    var _numeric_;
run;





/* 2. Append test data to training data */

DATA train2;
    SET train_custom test_custom;
RUN;

/* 3. Fit regression model and generate predictions */
/* PROC GLMSELECT DATA=train2 SEED=12345 PLOTS=ALL; */
/*     class Neighborhood; */

/*     MODEL LogSalePrice = OverallQual BsmtFinSF1 TotalBsmtSF GarageArea */
/*                         RemodelAge TotalSF BsmtFinSF1*TotalSF */
/*                         Neighborhood TotalSF*Neighborhood */
/*         / SELECTION=Forward(STOP=CV) */
/*           CVMETHOD=RANDOM(10) */
/*           STATS=ALL; */

/*     OUTPUT OUT=results PREDICTED=Predict; */
/* RUN; */

PROC GLMSELECT DATA=train2 SEED=12345 PLOTS=NONE;
    CLASS Neighborhood;

    MODEL LogSalePrice =
        OverallQual BsmtFinSF1 TotalBsmtSF GarageArea
        RemodelAge TotalSF BsmtFinSF1*TotalSF
        Neighborhood TotalSF*Neighborhood

        / SELECTION=STEPWISE(
            SELECT=SL
            STOP=SL
            CHOOSE=CV
            SLENTRY=0.15
            SLSTAY=0.15
          )
          CVMETHOD=RANDOM(10)
          HIERARCHY=SINGLE
          STATS=ALL;

    OUTPUT OUT=results PREDICTED=Predict;
RUN;

/* 4. Extract predictions for the test dataset */
/* DATA results2; */
/*     SET results; */
/*     WHERE Id > 1460; */

/*     IF MISSING(Predict) THEN SalePrice = .; */
/*     ELSE IF Predict > 0 THEN SalePrice = Predict; */
/*     ELSE SalePrice = 10000; */

/*     KEEP Id SalePrice; */
/* RUN; */

DATA results2;
    RETAIN Id SalePrice;
    SET results;
    WHERE Id > 1460;

    SalePrice = EXP(Predict);

    KEEP Id SalePrice;
RUN;

PROC SORT DATA=results2;
    BY Id;
RUN;


PROC EXPORT DATA=results2
    OUTFILE="/home/u64313784/sasuser.v94/submission2.csv"
    DBMS=CSV REPLACE;
    PUTNAMES=YES;
RUN;

/* PROC CONTENTS DATA=train_custom VARNUM; */
/* RUN; */

/* proc print data = train_custom(obs=10); */
/* run; */

