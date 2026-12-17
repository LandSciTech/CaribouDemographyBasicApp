##### **Objet** {#intro-purpose}

<img align="right" src="www/Female_caribou_and_calves.jpg" width="500">
L’objectif de cette application est de permettre aux utilisateurs d’explorer les projections de la dynamique des populations du caribou boréal. 

Ces projections tiennent compte de l’incertitude concernant l’état actuel des populations de caribou boréal et leur évolution future.

Les paramètres du modèle démographique des caribous, ainsi que l’incertitude associée à ces paramètres, sont estimés à partir des données disponibles sur la survie des caribous munis de colliers et sur le nombre de faons observés par femelle lors des relevés aériens, en utilisant le package R <a href="https://LandSciTech.github.io/bboutools/" target="_blank">bboutools</a>. 

Si l’ampleur des perturbations dans la zone d’étude est fournie au modèle, la connaissance des relations entre les taux démographiques du caribou et les niveaux de perturbation parmi les populations à l’échelle du pays est utilisée pour éclairer le modèle. La connaissance des relations entre la démographie et les perturbations est combinée aux données des relevés locaux à l’aide du progiciel <a href="https://LandSciTech.github.io/caribouMetrics/" target="_blank">caribouMetrics</a> R.

Ces estimations de paramètres servent à **projeter les changements probables de la population au fil du temps, en supposant qu’il n’y ait pas de modifications futures des taux moyens de survie et de recrutement**.

Nous projetons une valeur moyenne de la population au fil du temps ainsi qu’un ensemble de trajectoires plausibles, obtenues en sélectionnant aléatoirement des valeurs de paramètres dans les distributions d’incertitude estimées. 

Si l’information sur les perturbations n’est pas fournie, la variation entre les trajectoires plausibles indique une incertitude dans les données d’inventaire locales disponibles. L’incertitude peut être réduite en acquérant davantage de données démographiques. Si la zone d’étude est fortement perturbée, l’ajout de renseignements sur les perturbations réduira également l’incertitude. Il y a moins de variation entre les populations et moins d’incertitude là où les perturbations sont élevées.

Nous travaillons également sur des méthodes visant à réduire l'incertitude en utilisant la connaissance des perturbations dans le paysage et la relation entre les taux démographiques des caribous et les perturbations qui ont été observées dans les populations à travers le pays.

L’application permet aux utilisateurs d’ajouter et d’analyser des données sur les populations qui les intéressent. **Ils peuvent ensuite explorer comment la modification des taux de survie et de recrutement influencerait les résultats attendus pour les caribous**.

##### **Auteures**
Cette application a été créée par Sarah Endicott et Josie Hughes (Division des sciences de la faune et des paysages, Environnement et Changement climatique Canada) ainsi que Danielle Cantin (Service canadien de la faune, Environnement et Changement climatique Canada).

##### **Remerciements**
Guy Larocque et Rebecca Viejou (Service canadien des forêts, Ressources naturelles Canada) ont contribué à la conceptualisation de l’application et à la compilation des données disponibles.


