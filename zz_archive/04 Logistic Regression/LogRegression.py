# https://www.w3schools.com/python/python_ml_logistic_regression.asp
import numpy as np
from sklearn import linear_model

#Reshaped for Logistic function.
X = np.array([3.78, 2.44, 2.09, 0.14, 1.72, 1.65, 4.92, 4.37, 4.96, 4.52, 3.69, 5.88]).reshape(-1,1)
y = np.array([0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1])

logr = linear_model.LogisticRegression()
logr.fit(X,y)

#predict if tumor is cancerous where the size is 3.46mm:
predicted = logr.predict(X)
print(predicted)

preprobs = logr.predict_proba(X)
np.sum(preprobs,axis=1)