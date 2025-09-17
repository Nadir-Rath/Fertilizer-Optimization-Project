# Fertilizer-Optimization-Project
This is a pretty simple regression analysis in combination with a custom linear Lagrange optimization. It's used to illustrate how even just a few data points can theoretically be used to create real, usable business advice, even for small scale farmers.

By comparing various linear, logistic, and translogistic models we perform a couple of linear regressions of Nitrate in kg and Phosphate in kg onto Barley output in 100kg per hectare. After multiple assumption and hypothesis tests, we get a pretty interesting result:

The translogistic Model, which is basically a logistic take on a bivariate quadratic model, would most likely be the data's true shape. Since it adds too many highly multicolinear variables and our data pool is highly limited, our coefficients aren't significant enough. Because of that we end up with the classic Cobb-Douglas Production function (see pdf report). It has indications of misspecification, but is our best working solution. 

What this really means, is that our capability to make better estimates will dramatically improve with more data.

Anyways, anything else of relevance can be read up on the pdf report. 

Please note that this is my personal deep-dive and exploration of my university lectures at professor Ludwig von Auer's class on econometrics at Trier University.
He's an amazing teacher, love that man, wish he'd teach more people! His books are the best stuff ever if you want to learn econometric analysis!

https://www.amazon.de/-/en/Ökonometrie-Einführung-Ludwig-von-Auer/dp/3658426993/ref=sr_1_1?crid=1DQMLJOZY2702&dib=eyJ2IjoiMSJ9.GFhAnZhpZNWM9yZ5YF8HYPnwBW5i3WNvpodNOSY_8sNCR34S6jbfBJG7mQOf6ee0eifStL766qCWOw062uawYY_3af1GjAlvLOvg618FXeK5ZKpZ-Vb566L3OZjHwgqPouNg8KOFdrPBl5PtAE3AOXu7cN0MGe1Plw4ITocifdgMmnJVJCAZWZ_yzsS7GDoJlMdnPS8w5FeMfI-Xs1hChjiacsWnsc-YT5Ya2SzNLsE.vcjIdYuRBwxdiO_xeQRbs9H_pG1H8Eq8jEOr3l-bSqU&dib_tag=se&keywords=ökonometrie+von+auer&qid=1758119648&sprefix=Ökonometr%2Caps%2C75&sr=8-1

(This Links to his books if you're curious!)






