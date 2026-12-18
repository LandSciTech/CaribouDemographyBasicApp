## Comment téléverser ou mettre à jour les données

Tout d’abord il faut installer l’application. Il existe deux façons de le faire :

1.	Télécharger une version de l’application qui inclut tous les logiciels nécessaires pour l’exécuter ainsi que les données sur le caribou (voir la [page des versions](https://github.com/LandSciTech/CaribouDemographyBasicApp/releases)), ou
2.	Installer le package R dans votre propre version de R via la console R (voir les [instructions d’installation](https://github.com/LandSciTech/CaribouDemographyBasicApp?tab=readme-ov-file#installation) pour plus de détails). 

Seuls les utilisateurs qui ont installé le package R via la console R, plutôt qu’en utilisant la version de l’application qui inclut tous les logiciels nécessaires, peuvent modifier les données incluses dans l’application.

L’application utilise des données de survie et de recrutement du caribou, et peuvent également tenir compte des perturbations du paysage. Elles sont sauvegardées dans une feuille Google pour calculer les taux démographiques. Cela permet à plusieurs utilisateurs de collaborer à la modification des données. Ces données sont téléchargées et utilisées pour ajuster les modèles bayésiens de survie et de recrutement, et les résultats sont stockés dans le package R afin que les modèles n’aient pas besoin d’être réajustés à chaque utilisation de l’application.


**Pour modifier les données utilisées dans l’application, suivez ces étapes :**

1.  **Créez une feuille de calcul Google pour vos données d’inventaire.** La feuille de calcul doit suivre le format utilisé par ce [modèle de feuille de calcul Google Sheet](https://docs.google.com/spreadsheets/d/1i53nQrJXgrq3B6jO0ATHhSIbibtLq5TmmFL-PxGQNm8/edit?usp=sharing). Vous pouvez le copier et le remplir avec vos propres données. Les onglets «recruit_data » et « surv_data » doivent suivre le format utilisé par [bboutools](https://LandSciTech.github.io/bboutools/articles/bboutools.html#providing-data). L’onglet « population_estimates » fournit une estimation de la taille de la population de femelles qui servira de point de départ aux simulations. Pour chaque population, indiquez les limites inférieure et supérieure de la population de femelles estimée. Si plus d’une année d’estimations de population est fournie, seule la plus récente sera utilisée. L’onglet « perturbation » est facultatif et fournit des renseignements sur les perturbations pour chaque population. La colonne « Anthro » devrait être le pourcentage de la zone d’étude à moins de 500 mètres d’une perturbation anthropique, et la colonne « Fire_excl_anthro » devrait être le pourcentage de la zone restante qui a brûlé au cours des 40 dernières années. Il est important de noter que les méthodes de mesure des perturbations doivent être conformes à celles de l’analyse nationale de Johnson et. als  (2020). L’onglet « data_description » fournit un espace pour décrire les données qui sont rapportées dans les autres feuilles en plusieurs langues. Vous pouvez formater le texte dans la description en utilisant le langage Markdown, voir [ici](https://code-garage.com/blog/le-guide-simplifie-sur-la-syntaxe-markdown) pour un aide-mémoire sur ce format.

2.	**Partagez votre feuille Google pour qu’elle soit accessible dans l’application.** Cliquez sur le bouton « Share » (Partager) en haut à droite de la feuille. Donnez ensuite l’accès aux adresses courriel souhaitées ou définissez l’accès à «“Anyone with the link” can view the Sheet (Toute personne disposant du lien peut consulter la feuille). Copiez le lien pour le partager.
3.	Dans l’application, **cliquez sur le bouton « Mettre à jour les données », collez votre lien dans la zone de texte URL, puis cliquez sur « Mettre à jour ».**
4.	Si nécessaire, suivez les instructions pour autoriser l’application à accéder à votre compte Google Drive. Pour éviter cela, vous pouvez modifier les paramètres de la feuille Google pour permettre à « Toute personne disposant du lien » de la consulter.
5.	**Patientez pendant le réajustement du modèle, cela peut prendre environ 5 minutes.**
6.	L’application mettra automatiquement à jour les taux démographiques et les projections en fonction des nouvelles données.

## Détails techniques de l’ajustement du modèle {#technical-details}

L’application utilise le  <a href="https://landscitech.github.io/caribouMetrics/"
target="_blank">« package caribouMetrics R »</a>pour adapter les modèles bayésiens aux données démographiques du caribou. Si les données sur les perturbations ne sont pas fournies, les méthodes [« bboutools »](https://LandSciTech.github.io/bboutools/articles/bboutools.html) sont utilisées ; bboutools ajuste les modèles bayésiens logistiques de recrutement et de survie annuels à l’aide de modèles linéaires généralisés à effets mixtes où l’année est traitée comme un effet aléatoire [@dalgarno2025]. Si des données sur les perturbations sont fournies, un modèle bêta est ajusté en intégrant des covariables et des distributions a priori liées aux perturbations, fondées sur les relations entre les paramètres démographiques et les perturbations établies à l’échelle nationale [@hughes_integration_2025]. Consultez <a
href="https://landscitech.github.io/caribouMetrics/dev/articles/compare-bayesian-models.html"
target = "_blank">le site Web de caribouMetrics</a> pour une comparaison détaillée des deux modèles.

Les paramètres nécessaires pour alimenter les projections démographiques sont extraits du modèle bayésien. Les paramètres extraits comprennent la moyenne, l’écart-type et l’intervalle de crédibilité à 95 %, ainsi que la variation interannuelle de ces paramètres. Il est nécessaire d’extraire les paramètres du modèle plutôt que d’utiliser directement le modèle afin de pouvoir les modifier pour représenter différents scénarios. Ces modèles ne sont exécutés que lorsque les données sont mises à jour. Les taux obtenus sont ensuite stockés dans l’application et utilisés pour effectuer les projections.

Les taux démographiques de la population et leur variation attendue sont ensuite utilisés pour alimenter l’application dans le scénario « Actuel » et projeter l’évolution de la population de femelles au cours des 20 prochaines années. La fonction [`caribouMetrics::trajectoriesFromSummary()`](https://landscitech.github.io/caribouMetrics/reference/trajectoriesFromSummary.html) permet de générer des trajectoires échantillonnées à partir d’un modèle défini par les paramètres enregistrés. La fonction [`caribouMetrics::caribouPopGrowth()`](https://landscitech.github.io/caribouMetrics/reference/caribouPopGrowth.html) est ensuite utilisée pour exécuter un modèle démographique à deux stades, qui projette la croissance de la population sur une période de 20 ans. De plus, une trajectoire moyenne de la population est produite en utilisant uniquement les taux démographiques moyens dans le modèle, sans tenir compte de la variation interannuelle ni de l’incertitude associée aux moyennes.

Ce modèle démographique n’est réexécuté que lorsque l’utilisateur clique sur « Exécuter le modèle » et qu’au moins un des paramètres d’entrée a été modifié. Lorsqu’un scénario de rechange est ajouté, le même modèle est exécuté avec les taux démographiques fournis afin de projeter l’évolution de la population selon ce scénario.




# Références

