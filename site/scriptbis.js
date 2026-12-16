let data = [];

chargerJSON("./data_ephy.json").then((produitsData) => {
  if (Array.isArray(data)) {
    data = produitsData;
    console.log(`Nombre de produits chargés : ${data.length}`);
  }
});

// Exemple aux lignes 246 / 272 : utiliser produitsData (ou data si passé en argument)
document.addEventListener("DOMContentLoaded", () => {
  // Utiliser produitsData ici
});
async function chargerJSON(cheminFichier) {
  try {
    const reponse = await fetch(cheminFichier);

    if (!reponse.ok) {
      throw new Error(`Erreur HTTP : ${reponse.status}`);
    }

    return await reponse.json();
  } catch (erreur) {
    console.error("Impossible de charger le JSON :", erreur);
    return null;
  }
}

chargerJSON("./data_ephy.json").then((data) => {
  if (!Array.isArray(data)) return;

  console.log(`Nombre de data chargés : ${data.length}`);
  console.log("Premier produit :", data[0].nom_produit, data[0].numero_AMM);

  // Exemple : filtrer les data de type PPP
  const ppp = data.filter((p) => p.type_produit === "PPP");
  console.log("data PPP :", ppp);
});

function normaliser(texte) {
  return String(texte ?? "")
    .normalize("NFD")
    .replace(/[\u0300-\u036f]/g, "")
    .toLowerCase()
    .trim();
}

function formaterValeur(val) {
  if (Array.isArray(val)) {
    return val
      .map((v) => (typeof v === "object" && v !== null ? Object.values(v).join(" ") : String(v ?? "")))
      .join(", ");
  }
  if (typeof val === "object" && val !== null) {
    return Object.values(val).join(", ");
  }
  return String(val ?? "");
}

function afficherMessage(message) {
  const tbody = document.querySelector("#dataTable tbody");
  if (!tbody) return;
  tbody.innerHTML = `<tr><td colspan="3">${message}</td></tr>`;
}
const tbody = document.querySelector("#dataTable tbody");
function trierParColonne(liste, cleColonne, ordre = "asc") {
  if (!Array.isArray(liste)) return [];

  const facteur = ordre === "desc" ? -1 : 1;

  return [...liste].sort((a, b) => {
    const valA = formaterValeur(a?.[cleColonne] ?? "").trim();
    const valB = formaterValeur(b?.[cleColonne] ?? "").trim();

    if (!valA && !valB) return 0;
    if (!valA) return 1;  // Vides en fin de liste
    if (!valB) return -1;

    return valA.localeCompare(valB, "fr", { sensitivity: "base" }) * facteur;
  });
}
// Dans la section body du HTML, retourne les données filtrées, ou, à défaut "Aucun produit trouvé"
function renderTable(filteredData) {
  const tbody = document.querySelector("#dataTable tbody");
  if (!tbody) return;

  tbody.innerHTML = "";

  if (!Array.isArray(filteredData) || filteredData.length === 0) {
    afficherMessage("Aucun produit trouvé.");
    return;
  }
//Agence les données filtrées
  filteredData.forEach((item) => {
    const row = document.createElement("tr");

    // 1. Récupération des données produit à afficher
    const nom = formaterValeur(item.nom_produit ?? item.Nom_produit ?? "");
    const substances = formaterValeur(item.Substances_actives ?? item.substances_actives ?? "");
    const usages = formaterValeur(item.Culture ?? item.culture ?? "");
    const cibles = formaterValeur(item.Cible ?? item.cible ?? "");
    const application = formaterValeur(item.type_de_traitement ?? item.type_de_traitement ?? "");
    const AMM = formaterValeur(item.numero_AMM ?? item.Numero_AMM ?? "");
    const tculture = formaterValeur(item.Type_culture ?? item.type_culture ?? "");
    const ndnom = formaterValeur(item.seconds_noms_commerciaux ?? "");

    // 2. Première cellule : création du lien hypertexte vers produit.html
  
    const tdNom = document.createElement("td");
const lien = document.createElement("a");
lien.href = `produit.html?&nom=${encodeURIComponent(nom)}&usages=${encodeURI(usages)}&cible=${encodeURI(cibles)}`;
lien.textContent = nom;
tdNom.appendChild(lien);

if (typeof ndnom === "string" && ndnom.trim() !== "") {
  const sousTitre = document.createElement("p");
  sousTitre.textContent = ndnom.trim();
  sousTitre.classList.add("sous-titre-produit");
  tdNom.appendChild(sousTitre);
}

    // 3. Deuxième et troisième cellules : texte simple
    const tdSubstances = document.createElement("td");
    tdSubstances.textContent = substances;

    const tdUsages = document.createElement("td");
    tdUsages.textContent = usages;
    const tdtculture = document.createElement("td");
    tdtculture.textContent = tculture;
    const tdApplication = document.createElement("td");
    tdApplication.textContent = application;
    const tdCibles = document.createElement("td");
    tdCibles.textContent = cibles;
    const tdAMM = document.createElement("td");
    tdAMM.textContent = AMM;

    // 4. Assemblage de la ligne dans le tableau (actuellement, des constantes non utilisées ont été indiquées, telles que AMM et application)
    row.append(tdNom, tdSubstances,tdUsages, tdCibles);
    tbody.appendChild(row);
  });
}

function recupererValeur(item, clesPossibles) {
  for (const cle of clesPossibles) {
    if (item[cle] !== undefined && item[cle] !== null) {
      return item[cle];
    }
  }
  return "";
}
//Filtre les données en fonction des critères indiqués
function filterData() {
  //Récupère les données
  const nomFilter = normaliser(document.getElementById("searchNomProduit")?.value);
  const substanceFilter = normaliser(document.getElementById("searchSubstances_actives")?.value);
  const usageFilter = normaliser(document.getElementById("searchUsagesSelect")?.value);
  const tcultureFilter = normaliser(document.getElementById("searchtCulturesSelect")?.value);
  const cibleFilter = normaliser(document.getElementById("searchCible")?.value);
  const AMMFilter = normaliser(document.getElementById("searchAMM")?.value);
  const categorieFilter = document.getElementById("searchCategorie")?.value ?? "";
  const filtered = data.filter((item) => {
    const nomProduit = normaliser(
      formaterValeur(recupererValeur(item, ["nom_produit", "Nom_produit","seconds_noms_commerciaux"]))
    );
    const ndnom = normaliser(
      formaterValeur(recupererValeur(item, ["seconds_noms_commerciaux"]))
    );
    const substances = normaliser(
      formaterValeur(recupererValeur(item, ["Substances_actives", "substances_actives"]))
    );
    const usages = normaliser(
      formaterValeur(recupererValeur(item, ["Culture", "culture"]))
    );
    const tculture = normaliser(
      formaterValeur(recupererValeur(item, ["type_culture", "Type_culture"]))
    );
    const cible = normaliser(
      formaterValeur(recupererValeur(item, ["Cible", "cible"]))
    );
    const AMM = normaliser(
      formaterValeur(recupererValeur(item, ["numero_AMM", "Numero_AMM"]))
    );

    // Chaque critère rempli doit correspondre (logique ET)
    const matchNom = nomFilter === "" || nomProduit.includes(nomFilter) || ndnom.includes(nomFilter);
    const matchSubstance = substanceFilter === "" || substances.includes(substanceFilter);
    const matchUsage = usageFilter === "" || usages.includes(usageFilter);
    const matchCible = cibleFilter === "" || cible.includes(cibleFilter);
    const matchAMM = AMMFilter === "" || AMM.includes(AMMFilter);
    const matchtculture = tcultureFilter === "" || tculture.includes(tcultureFilter);
    const matchCases = matchCasesCochees(item);
    return matchNom && matchSubstance && matchUsage && matchCible && matchCases && matchAMM && matchtculture;
  });
const triees = trierParColonne(filtered, "Substances_actives", "asc");
renderTable(triees);
}
function interpreterBooleen(val) {
  if (typeof val === "boolean") return val;
  if (typeof val === "number") return val === 1 ? true : val === 0 ? false : null;
  if (typeof val === "string") {
    const clean = normaliser(val);
    if (["oui", "yes", "true", "1", "vrai", "professionnel"].includes(clean)) {
      return true;
    }
    if (
      ["non", "no", "false", "0", "faux", "amateur / emploi autorisé dans les jardins"].includes(clean)
    ) {
      return false;
    }
  }
  return null;
}

function matchCasesCochees(item) {
  const casesCochees = document.querySelectorAll("input.filtre-case:checked");

  // Chaque case cochée doit correspondre à une valeur vraie sur l'élément (ET logique)
  return Array.from(casesCochees).every((checkbox) => {
    const colonne = checkbox.dataset.colonne;
    if (!colonne) return true;

    const valBrute = recupererValeur(item, [colonne, colonne.toLowerCase()]);
    return interpreterBooleen(valBrute) === true;
  });
}
function resetFilters() {
  // Vide tous les champs de saisie et listes déroulantes de la page
  document.querySelectorAll("input, select").forEach((champ) => {
    champ.value = "";
  });
  tbody.innerHTML = ""
document.querySelectorAll('input[type="checkbox"]').forEach((checkbox) => {
  checkbox.checked = false;
});
}
function remplirSelectCategorie(items) {
  const select = document.getElementById("searchUsagesSelect");
  if (!select || !Array.isArray(items)) return;

  // Garde uniquement l'option par défaut ("Toutes les catégories")
  select.innerHTML = `<option value="">Toutes les catégories</option>`;

  // Récupère les valeurs uniques non vides, triées par ordre alphabétique
  const categoriesUniques = [
    ...new Set(
      items
        .map((item) => formaterValeur(recupererValeur(item, ["culture", "Culture"])).trim())
        .filter((val) => val !== "" && val !== "—")
    ),
  ].sort((a, b) => a.localeCompare(b, "fr"));

  categoriesUniques.forEach((cat) => {
    const option = document.createElement("option");
    option.value = cat;
    option.textContent = cat;
    select.appendChild(option);
  });
}

function remplirSelectCategorie2(items) {
  const select = document.getElementById("searchtCulturesSelect");
  if (!select || !Array.isArray(items)) return;

  // Garde uniquement l'option par défaut ("Toutes les catégories")
  select.innerHTML = `<option value="">Toutes les catégories</option>`;

  // Récupère les valeurs uniques non vides, triées par ordre alphabétique
  const categoriesUniques = [
    ...new Set(
      items
        .map((item) => formaterValeur(recupererValeur(item, ["type_culture", "Type_culture"])).trim())
        .filter((val) => val !== "" && val !== "—")
    ),
  ].sort((a, b) => a.localeCompare(b, "fr"));

  categoriesUniques.forEach((cat) => {
    const option = document.createElement("option");
    option.value = cat;
    option.textContent = cat;
    select.appendChild(option);
  });
}
async function initialiserApp() {
  const chargements = await chargerJSON("./data_ephy.json");
  if (!Array.isArray(chargements)) {
    afficherMessage("Erreur de chargement des données.");
    return;
  }

  data = chargements;
  console.log(`Nombre de produits chargés : ${data.length}`);

  // Maintenant que `data` est bien chargée, on remplit les listes déroulantes
  remplirSelectCategorie(data);
  remplirSelectCategorie2(data);
}

document.addEventListener("DOMContentLoaded", () => {
  initialiserApp();
});
document.addEventListener("DOMContentLoaded", () => {
  const btnRechercher = document.getElementById("btnRechercher");
  const btnReset = document.getElementById("btnReset");

  if (btnRechercher && typeof filterData === "function") {
    btnRechercher.addEventListener("click", filterData);
  }

  if (btnReset) {
    btnReset.addEventListener("click", resetFilters);
  } else {
    console.error("Bouton #btnReset introuvable dans le HTML.");
  }
});
document.addEventListener("DOMContentLoaded", () => {
  // Champs texte : mise à jour au fur et à mesure de la saisie
  const champsTexte = [
    "searchNomProduit",
    "searchSubstances_actives",
    "searchUsages",
    "searchCible"
  ];

  champsTexte.forEach((id) => {
    const el = document.getElementById(id);
    el?.addEventListener("input", filterData);
  });

  // Listes déroulantes et cases à cocher : mise à jour immédiate au changement
  document.getElementById("searchCategorie")?.addEventListener("change", filterData);
  document.getElementById("searchnom_produit")?.addEventListener("change", filterData);
  document.getElementById("searchCible")?.addEventListener("change", filterData);
  document.querySelectorAll('input[type="checkbox"]').forEach((checkbox) => {
    checkbox.addEventListener("change", filterData);
  });

  // Boutons existants
  document.getElementById("btnRechercher")?.addEventListener("click", filterData);
  document.getElementById("btnReset")?.addEventListener("click", resetFilters);
});