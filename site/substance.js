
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

function normaliser(texte) {
  return String(texte ?? "")
    .normalize("NFD")
    .replace(/[\u0300-\u036f]/g, "")
    .toLowerCase()
    .trim();
}

function echapperHtml(texte) {
  return String(texte ?? "")
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;");
}

function formaterValeur(val) {
  if (val === null || val === undefined || val === "") {
    return "—";
  }
  if (Array.isArray(val)) {
    return val
      .map((v) => (typeof v === "object" && v !== null ? JSON.stringify(v) : String(v ?? "")))
      .join(", ");
  }
  if (typeof val === "object") {
    return JSON.stringify(val);
  }
  return String(val);
}

function lireBooleen(val) {
  if (typeof val === "boolean") return val;
  if (typeof val === "string") {
    const v = val.trim().toLowerCase();
    if (["true", "oui", "o", "1", "yes", "professionnel"].includes(v)) return true;
    if (
      ["false", "non", "n", "0", "no", "amateur / emploi autorisé dans les jardins"].includes(v)
    ) {
      return false;
    }
  }
  return null;
}

function obtenirLibelleColonne(cleTechnique, listeConsignes) {
  if (!Array.isArray(listeConsignes)) {
    return cleTechnique;
  }
  for (const objetConsigne of listeConsignes) {
    if (objetConsigne && Object.prototype.hasOwnProperty.call(objetConsigne, cleTechnique)) {
      return objetConsigne[cleTechnique];
    }
  }
  return cleTechnique;
}


function construireUrlProduit(ligne) {
  const nomProd = String(
    ligne.nom_produit ?? ligne.Nom_produit ?? ligne.produit ?? ligne.Produit ?? ""
  ).trim();
  const params = new URLSearchParams({ nom: nomProd });

  const usage = String(ligne.culture ?? ligne.usages ?? "").trim();
  const cible = String(ligne.cible ?? "").trim();

  if (usage) params.set("usages", usage);
  if (cible) params.set("cible", cible);

  return `./produit.html?${params.toString()}`;
}

async function initialiserPageSubstance() {
  const conteneur = document.getElementById("listeProduit");
  if (!conteneur) return;

  const params = new URLSearchParams(window.location.search);
  const substanceRecherche = params.get("substance");

  if (!substanceRecherche) {
    conteneur.innerHTML = `<p>Aucune substance spécifiée dans l'URL.</p>`;
    return;
  }

  conteneur.innerHTML = `<p>Chargement des données...</p>`;

  const [substances] = await Promise.all([
    chargerJSON("./data_substances_actives.json"),
    chargerJSON("./consignes.json"),
  ]);

  if (!Array.isArray(substances)) {
    conteneur.innerHTML = `<p>Erreur lors du chargement des données.</p>`;
    return;
  }

  const normeRecherche = normaliser(substanceRecherche);

  // Toutes les lignes correspondant à la substance active recherchée
  const lignesSubstance = substances.filter((item) => {
    if (!item || typeof item !== "object") return false;
    const substanceItem =
      item.substance_lisse ??
      item.Substance_lisse ??
      "";
    return normaliser(substanceItem) === normeRecherche;
  });

  if (lignesSubstance.length === 0) {
    conteneur.innerHTML = `<p>Substance introuvable : <strong>${echapperHtml(substanceRecherche)}</strong>.</p>`;
    return;
  }

  const premiereLigne = lignesSubstance[0];
 const nomSubstance = String(
  premiereLigne.Substance_lisse ??
    premiereLigne.substance_lisse ??
    substanceRecherche
).trim();


  // Dédoublonnage des produits associés à cette substance
  const produitsVus = new Set();
  const lignesProduits = [];

  for (const ligne of lignesSubstance) {
    const nomProd = String(
      ligne.nom_produit ?? ligne.Nom_produit ?? ligne.produit ?? ligne.Produit ?? ""
    ).trim();
    if (!nomProd) continue;

    const cleProd = normaliser(nomProd);
    if (produitsVus.has(cleProd)) continue;
    produitsVus.add(cleProd);

    const urlProduit = construireUrlProduit(ligne);
    lignesProduits.push(`
      <tr>
        <th scope="row">Produit</th>
        <td><a href="${echapperHtml(urlProduit)}">${echapperHtml(nomProd)}</a></td>
      </tr>
    `);
  }


  conteneur.innerHTML = `
    <h2>${echapperHtml(nomSubstance)}</h2>
    <table class="fiche-table">
      <tbody>
        ${lignesProduits.join("") || `<tr><td>Aucun produit associé</td></tr>`}
      </tbody>
    </table>
  `;
}

document.addEventListener("DOMContentLoaded", initialiserPageSubstance);