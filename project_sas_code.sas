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


/* proc print data = work.traindata(obs=10); */
/* run; */

/* PROC CONTENTS DATA=work.traindata; */
/* RUN; */

/* PROC MEANS DATA=work.traindata N NMISS MIN MAX MEAN; */
/* RUN; */


/* proc print data = work.testdata(obs=10); */
/* run; */

/* PROC CONTENTS DATA=work.testdata; */
/* RUN; */

/* PROC MEANS DATA=work.testdata N NMISS MIN MAX MEAN; */
/* RUN; */

proc sgplot data=work.traindata;
    reg x=GrLivArea y=SalePrice;
run;

proc corr data=work.traindata;
    var SalePrice GrLivArea;
run;

proc reg data = work.traindata;
model SalePrice = GrLivArea / stb clb VIF scorr1 scorr2;
run;

data work.traindata;
    set work.traindata;
    if Id = 1299 then delete;
    if Id = 524 then delete;
run;

proc reg data=work.traindata plots=diagnostics;
    model SalePrice = GrLivArea
        / clb press influence spec;

    id Id;

    output out=m1_diagnostics
        p=Predicted
        r=Residual
        rstudent=RStudent
        h=Leverage
        cookd=CookD
        dffits=DFFITS;
run;

proc sort data=m1_diagnostics;
    by descending CookD;
run;

proc print data=m1_diagnostics(obs=5);
    var Id CookD SalePrice GrLivArea;
run;


/* objective 1 - start */
data train_clean;
    set work.traindata;
	LogSalePrice = log(SalePrice);
	LogGrLivArea = log(GrLivArea);
run;

proc reg data=train_clean plots=diagnostics;
    M1: model SalePrice = GrLivArea / clb press influence spec;
    M2: model LogSalePrice = GrLivArea / clb press influence spec;
    M3: model LogSalePrice = LogGrLivArea / clb press influence spec;
run;
/* objective 1 - end */


/* objective 2 - start */

proc corr data=train_clean;
    var SalePrice GrLivArea FullBath;
run;

proc sgplot data=train_clean;
    vbox SalePrice / category=FullBath;
run;


proc reg data=train_clean plots=diagnostics;
    model SalePrice = GrLivArea FullBath
        / press influence spec vif tol clb;

    id Id;

    output out=mlr_diagnostics
        p=Predicted
        r=Residual
        rstudent=RStudent
        h=Leverage
        cookd=CookD
        dffits=DFFITS;
run;


proc reg data=train_clean plots=diagnostics;

    MLR1: model SalePrice = GrLivArea FullBath
        / press vif spec;

    MLR2: model LogSalePrice = GrLivArea FullBath
	/ press vif spec;

    MLR3: model LogSalePrice = LogGrLivArea FullBath
        / press vif spec;

	run;

	data train_clean;
		set train_clean;
		if Id = 54 then delete;
	run;

	proc reg data=train_clean;
		MLR4: model LogSalePrice = LogGrLivArea FullBath
        / press vif spec influence;

		id Id;

		output out=mlr3_diagnostics
        cookd=CookD
        h=Leverage
        rstudent=RStudent;
	run;
quit;

proc sort data=mlr3_diagnostics;
    by descending RStudent;
run;

proc print data=mlr3_diagnostics(obs=10);
    var Id SalePrice GrLivArea FullBath
	CookD Leverage RStudent;
run;

data high_residuals;
    set mlr3_diagnostics;
    if abs(RStudent) > 3 and not missing(RStudent);
run;

proc print data=high_residuals;
    var Id SalePrice GrLivArea FullBath
	RStudent Leverage CookD;
run;
/* objective 2 - end */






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

proc glmselect data=train_custom seed=123;

    class Neighborhood HouseStyle MSZoning
          KitchenQual ExterQual BsmtQual
          GarageType SaleCondition CentralAir / missing;

    model LogSalePrice =
        LogGrLivArea LogLotArea
        OverallQual OverallCond
        HouseAge RemodelAge
        TotalSF TotalBath
        GrLivArea TotalBsmtSF
        GarageCars GarageArea
        FullBath HalfBath Fireplaces
        BedroomAbvGr KitchenAbvGr
        Neighborhood HouseStyle MSZoning
        KitchenQual ExterQual BsmtQual
        GarageType SaleCondition CentralAir

        / selection=stepwise(stop=CV) cvmethod=random(5)
          stats=all;
run;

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


proc glmselect data=train_custom seed=12345;
    class Neighborhood;

    step: model LogSalePrice =
        LotArea | OverallQual | YearBuilt | YearRemodAdd | BsmtFinSF1 | TotalBsmtSF | '1stFlrSF'n | GrLivArea | FullBath | HalfBath | TotRmsAbvGrd | GarageCars | GarageArea | RemodelAge | TotalSF | Neighborhood @2
        /* / selection=stepwise(select=AIC choose=PRESS) */
        / selection=stepwise(stop=CV) cvmethod=random(5)
          hierarchy=single stats=all;
run;
proc glmselect data=train_custom seed=12345;
    class Neighborhood;

    forward: model LogSalePrice =
        LotArea | OverallQual | YearBuilt | YearRemodAdd | BsmtFinSF1 | TotalBsmtSF | '1stFlrSF'n | GrLivArea | FullBath | HalfBath | TotRmsAbvGrd | GarageCars | GarageArea | RemodelAge | TotalSF | Neighborhood @2
        /* / selection=stepwise(select=AIC choose=PRESS) */
        / selection=Forward(stop=CV) cvmethod=random(5)
          hierarchy=single stats=all;
run;
proc glmselect data=train_custom seed=12345;
    class Neighborhood;

    backward: model LogSalePrice =
        LotArea | OverallQual | YearBuilt | YearRemodAdd | BsmtFinSF1 | TotalBsmtSF | '1stFlrSF'n | GrLivArea | FullBath | HalfBath | TotRmsAbvGrd | GarageCars | GarageArea | RemodelAge | TotalSF @2
        /* / selection=stepwise(select=AIC choose=PRESS) */
        / selection=Backward(stop=CV) cvmethod=random(5)
          hierarchy=single stats=all;
run;



/* 2. Append test data to training data */
DATA train2;
    SET train_custom work.testdata;
RUN;

/* 3. Fit regression model and generate predictions */
PROC GLMSELECT DATA=train2 SEED=12345 PLOTS=ALL;

    MODEL SalePrice = OverallQual GrLivArea GarageArea
                      TotalBsmtSF YearBuilt FullBath
                      '1stFlrSF'n '2ndFlrSF'n
        / SELECTION=BACKWARD(STOP=CV)
          CVMETHOD=RANDOM(10)
          STATS=ALL;

    OUTPUT OUT=results PREDICTED=Predict;
RUN;


/* 4. Extract predictions for the test dataset */
DATA results2;
    SET results;
    WHERE Id > 1460;

    IF MISSING(Predict) THEN SalePrice = .;
    ELSE IF Predict > 0 THEN SalePrice = Predict;
    ELSE SalePrice = 10000;

    KEEP Id SalePrice;
RUN;


PROC CONTENTS DATA=train_custom VARNUM;
RUN;

proc print data = train_custom(obs=10);
run;

