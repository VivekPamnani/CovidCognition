from imports import *


# Create a class to hold the data for a GLM model.
# It should hold the model, the x type (nuisance or real), the model formula, and y type (cognitive or mental)
class glmModel:
    def __init__(self, model, formula, x_type, y_type):
        """
        _summary_

        Parameters
        ----------
        model : GLMResultsWrapper
            _description_
        formula : str
            Of of the form "y ~ x1 + x2 + x3 + ..."
        x_type : str
            Whether the predictors are 'nuisance' or 'real' variables.
        y_type : str
            Whether the response variable is 'cognitive' or 'mental'.
        """
        self.model = model
        self.x_type = x_type
        self.formula = formula
        self.y_type = y_type

    # function to get the name of the object
    def __str__(self) -> str:
        return self.formula

    @property
    def isResidualNormal(self) -> tuple[bool, float]:
        """
        Property to check if the residuals are normally distributed. Returns True if they are, False if they are not.
        """
        shapiro_p = sp.shapiro(self.model.resid_response)[1]
        isNormal = shapiro_p <= 0.05
        # return (str(isNormal) + (' (p = ' + str(round(shapiro_p, 2)) + ')' if not isNormal else ''))
        return isNormal, shapiro_p
    
    # function to see if the residuals are normally distributed


# Create a class to hold the data for different groupings. 
# It should hold a list of models, a list of dataframes, a list of model names, and a list of model descriptions. 
# It should also have a method to print the model names and descriptions, and a method to print the model results. 
# It should also store the dataframes in a dictionary, with the keys being the model names. 
# It should also have a method to print the model results for a specific model. 
# It should also save the first category in series.cat.categories for categorical variables.
class glmResults:
    def __init__(self, name, df = pd.DataFrame()):
        self.name = name
        self._description = ''
        # self.models = []
        self.nuisance_models: list[glmModel] = []
        self.real_models: list[glmModel] = []
        # self.model_names = []
        # self.model_descriptions = []
        self.data = df
        self.first_category: dict[str,str] = {
            'covid_grp': '',
            'gender': '',
            'region': '',
            'education_upd': '',
            'mentalhealthseekinghelp': '',
            'comorbidity_sum': '',
            'vaccinecovidsequenceupd': '',
            'netinfectioncount': '',
        }

        # Populat`e the first category dictionary
        if not df.empty:
            for col in self.first_category:
                if df[col].dtype == 'category':
                    self.first_category[col] = df[col].cat.categories.tolist()[0]

    
    # function to get the name of the object
    def __str__(self) -> str:
        return self.name

    @property
    def description(self):
        return self._description

    @description.setter
    def description(self, txt):
        self._description = txt
        
    def refresh_first_category(self):
        for col in self.first_category:
            if self.data[col].dtype == 'category':
                self.first_category[col] = self.data[col].cat.categories.tolist()[0]

    def set_dataframe(self, dataframe):
        self.data = dataframe
