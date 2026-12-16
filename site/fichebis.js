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

function formaterValeur(val) {
  if (val === null || val === undefined || val === "") {
    return "—";
  }
  if (Array.isArray(val)) {
    return val
      .map((v) => (typeof v === "object" && v !== null ? JSON.stringify(v) : String(v ?? "")))
      .join("; ");
  }
  if (typeof val === "object") {
    return JSON.stringify(val);
  }
  return String(val);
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

async function fichierExiste(url) {
  try {
    const reponse = await fetch(url, { method: "HEAD" });
    return reponse.ok;
  } catch {
    return false;
  }
}

async function afficherLiensTelechargement(nomProduit) {
  const fds = document.getElementById("fiche-produit");
  if (!fds) return;

  const urlPdffds = `./fiches_securite/${encodeURIComponent(nomProduit)}.pdf`;
  const urlPdffp = `./fiches_produits/${encodeURIComponent(nomProduit)}.pdf`;
  const nomTelechargement = `${nomProduit}.pdf`;

  const [disponiblefds, disponiblefp] = await Promise.all([
    fichierExiste(urlPdffds),
    fichierExiste(urlPdffp),
  ]);

  const blocsHtml = [];

  if (disponiblefds) {
    blocsHtml.push(`
      <p>
        <a href="${urlPdffds}" target="_blank" download="${nomTelechargement}">
          <img src="./dl.png" width="20" height="20" alt="" />
          Télécharger la fiche de sécurité
        </a>
      </p>
    `);
  }

  if (disponiblefp) {
    blocsHtml.push(`
      <p>
        <a href="${urlPdffp}" target="_blank" download="${nomTelechargement}">
          <img src="./dl.png" width="20" height="20" alt="" />
          Télécharger la fiche produit
        </a>
      </p>
    `);
  }

  fds.innerHTML = blocsHtml.join("");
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

const clesBooleennes = [
  "agri_bio",
  "jardins",
  "bio_amateur",
  "faible_risque"
];

const clesTags = [...clesBooleennes, "gamme_usage","etat_usage"];
function echapperHtml(texte) {
  return String(texte ?? "")
    .replace(/&/g, "&amp;")
    .replace(/</g, "&lt;")
    .replace(/>/g, "&gt;")
    .replace(/"/g, "&quot;");
}

function extraireChampSubstance(ligne) {
  if (!ligne || typeof ligne !== "object") return "";
  return (
    ligne.substance_lisse ??
    ligne.Substance_lisse ??
    ligne.categorie_substance_lisse ??
    ligne.Categorie_substance_lisse ??
    ligne.substance ??
    ligne.Substance ??
    ""
  );
}

function construireLiensSubstances(produit, listeSubstancesJson, nomProduitCourant = "") {
  const refArray = Array.isArray(listeSubstancesJson) ? listeSubstancesJson : [];
  const normeNomProduit = normaliser(
    nomProduitCourant || produit.nom_produit || produit.Nom_produit || ""
  );

  // 1. Récupère toutes les lignes de data_substances_actives correspondant au produit
  const lignesDuProduit =
    normeNomProduit !== ""
      ? refArray.filter((item) => {
          if (!item || typeof item !== "object") return false;
          const nomItemProduit = normaliser(
            item.nom_produit ?? item.Nom_produit ?? item.produit ?? item.Produit ?? ""
          );
          return nomItemProduit === normeNomProduit;
        })
      : [];

  const vus = new Set();
  const liens = [];

  function decouperSubstances(valeur) {
  if (Array.isArray(valeur)) {
    return valeur.map((s) => String(s ?? "").trim()).filter(Boolean);
  }

  const texte = String(valeur ?? "").trim();
  if (!texte) return [];

  return texte
    .split(/\s*(?:;|\|\||\r?\n)\s*/)
    .map((s) => s.trim())
    .filter(Boolean);
}
  // 2. Construit un lien avec la valeur substance_lisse pour chaque ligne du produit
  for (const ligne of lignesDuProduit) {
    const valSub = extraireChampSubstance(ligne);

    const morceaux = decouperSubstances(extraireChampSubstance(ligne));

    for (const sub of morceaux) {
      const cleNorm = normaliser(sub);
      if (!cleNorm || vus.has(cleNorm)) continue;
      vus.add(cleNorm);

      const urlSubstance = `./substance.html?substance=${encodeURIComponent(sub)}`;
      liens.push(`<a href="${echapperHtml(urlSubstance)}">${echapperHtml(sub)}</a>`);
    }
  }

  if (liens.length > 0) {
    return liens.join(";");
  }

  // 3. Repli sur le champ du produit si aucune ligne correspondante dans data_substances_actives.json
  const rawSubProduit = extraireChampSubstance(produit) || produit.Substances_actives;
  const substancesRepli = decouperSubstances(rawSubProduit);

  if (substancesRepli.length > 0) {
    return substancesRepli
      .map((sub) => {
        const urlSubstance = `./substance.html?substance=${encodeURIComponent(sub)}`;
        return `<a href="${echapperHtml(urlSubstance)}">${echapperHtml(sub)}</a>`;
      })
      .join("; ");
  }

  return echapperHtml(formaterValeur(rawSubProduit));
}
function construireTags(produit, consignes) {
  const tags = [];

  // 1. Tags booléens (affichés quand la condition est vraie)
  for (const cle of clesBooleennes) {
    if (!(cle in produit)) continue;

    const etat = lireBooleen(produit[cle]);
    if (etat === true) {
      const libelle = obtenirLibelleColonne(cle, consignes);
      tags.push(`<span class="tag tag--actif">${libelle}</span>`);
    }
  }

  // 2. Tag pour la gamme d'usage : affiche directement sa valeur
  const valeurGamme = formaterValeur(produit.gamme_usage).trim();
  if (valeurGamme && valeurGamme !== "—") {
    tags.push(`<span class="tag tag--info">${valeurGamme}</span>`);
  }
  // 2. Tag pour l'état de vente : affiche directement sa valeur
  const valeuretat = formaterValeur(produit.etat_usage).trim();
  if (valeuretat && valeuretat !== "—") {
    if(valeuretat == "Autorisé"){
    tags.push(`<span class="tag tag--etat">${valeuretat}</span>`);
    }
    else if (valeuretat == "Autorisé (Provisoire)"){
      tags.push(`<span class="tag tag--etatap">${valeuretat}</span>`);
    }else{
      tags.push(`<span class="tag tag--etatr">${valeuretat}</span>`);
    }
  }
  // Utiliser la table de données pour chercher les substances du produit
  //
  //const produitsubstance = datasubstance.find((item) => {
  //const valeursubstance = formaterValeur(produit.Substances_actives).trim();
  //const urlsubstance = `./substance.html`;
  //return (
  //  normaliser(nomItem) === normaliser(nomRecherche) 
  //);
  //
  //});
return tags.join("");
}
function extraireListeUsages(lignesProduit) {
  const liste = Array.isArray(lignesProduit) ? lignesProduit : [lignesProduit];
  const vus = new Set();
  const usagesDistincts = [];

  for (const ligne of liste) {
    if (!ligne || typeof ligne !== "object") continue;

    const usage = String(ligne.culture ?? ligne.usages ?? "").trim();
    const cible = String(ligne.cible ?? "").trim();

    if (!usage && !cible) continue;

    const libelleUsage = cible ? `${usage} — ${cible}` : usage;
    const cleNorm = normaliser(libelleUsage);

    if (vus.has(cleNorm)) continue;
    vus.add(cleNorm);

    usagesDistincts.push({
      usage,
      cible,
      libelle: libelleUsage,
    });
  }

  return usagesDistincts;
}
function construireUrlFicheProduit(nomProduit, culture, cible) {
  const params = new URLSearchParams();
  if (nomProduit) params.set("nom", nomProduit);
  if (culture) params.set("usages", culture);
  if (cible) params.set("cible", cible);
  return `./produit.html?${params.toString()}`;
}

function construireTableauUsages(lignesProduit, consignes = [], nomProduit = "") {
  const liste = Array.isArray(lignesProduit) ? lignesProduit : [lignesProduit];
  const vus = new Set();
  const lignesHtml = [];

  for (const ligne of liste) {
    if (!ligne || typeof ligne !== "object") continue;

    const nomLigne = String(
      ligne.nom_produit ?? ligne.Nom_produit ?? nomProduit ?? ""
    ).trim();
    const culture = String(ligne.culture ?? ligne.usages ?? "").trim();
    const cible = String(ligne.cible ?? "").trim();

    if (!culture && !cible) continue;

    const cleUnique = `${normaliser(culture)}||${normaliser(cible)}`;
    if (vus.has(cleUnique)) continue;
    vus.add(cleUnique);

    const urlFiche = construireUrlFicheProduit(nomLigne, culture, cible);
    const celluleCulture = culture
      ? `<a href="${echapperHtml(urlFiche)}">${echapperHtml(culture)}</a>`
      : "—";
    const celluleCible = cible
      ? `<a href="${echapperHtml(urlFiche)}">${echapperHtml(cible)}</a>`
      : "—";

    lignesHtml.push(`
      <tr>
        <td>${celluleCulture}</td>
        <td>${celluleCible}</td>
      </tr>
    `);
  }

  if (lignesHtml.length === 0) {
    return "";
  }

  const enteteCulture = obtenirLibelleColonne("culture", consignes);
  const enteteCible = obtenirLibelleColonne("Cible", consignes);

  return `
    <table class="fiche-table usages-table">
      <thead>
        <tr>
          <th scope="col">${echapperHtml(enteteCulture)}</th>
          <th scope="col">${echapperHtml(enteteCible)}</th>
        </tr>
      </thead>
      <tbody>
        ${lignesHtml.join("")}
      </tbody>
    </table>
  `;
}
async function initialiserPageProduit() {
  const conteneur = document.getElementById("detailProduit");
  if (!conteneur) return;

  const params = new URLSearchParams(window.location.search);
  const nomRecherche = params.get("nom");
  const usageRecherche = params.get("usages")
  const cibleRecherche = params.get("cible")

  if (!nomRecherche) {
    conteneur.innerHTML = `<p>Aucun produit spécifié dans l'URL.</p>`;
    return;
  }

  conteneur.innerHTML = `<p>Chargement des données...</p>`;

  const [data, consignes,substance] = await Promise.all([
    chargerJSON("./data_ephy.json"),
    chargerJSON("./consignes.json"),
    chargerJSON("./data_substances_actives.json"),
  ]);

  if (!Array.isArray(data) || !Array.isArray(consignes)) {
    conteneur.innerHTML = `<p>Erreur lors du chargement des données.</p>`;
    return;
  }

    const produit = data.find((item) => {
    const nomItem = item.nom_produit ?? item.Nom_produit ?? "";
    const usageItem = item.culture ?? "";
    const cibleItem = item.cible ?? "";
    return (
    normaliser(nomItem) === normaliser(nomRecherche) &&
    normaliser(usageItem) === normaliser(usageRecherche) &&
    normaliser(cibleItem) === normaliser(cibleRecherche)
  );
})
  const produitg = data.find((item) => {
    const nomItem = item.nom_produit ?? "";
    return (
    normaliser(nomItem) === normaliser(nomRecherche)
  );
})
  if (produitg && !produit) {
  const nomProduitFallback =
    produitg.nom_produit ?? produitg.Nom_produit ?? nomRecherche;
  const normeNom = normaliser(nomProduitFallback);

  const lignesAssociees = Array.isArray(produitg)
    ? produitg
    : Array.isArray(data)
      ? data.filter(
          (item) =>
            item &&
            typeof item === "object" &&
            normaliser(item.nom_produit ?? item.Nom_produit ?? "") === normeNom
        )
      : [produitg];

  const tableauUsages = construireTableauUsages(lignesAssociees, consignes);
  const liensSubstancesFallback = construireLiensSubstances(
    produitg,
    substance,
    nomProduitFallback
  );
  const htmlTags = construireTags(produitg, consignes);

  const lignesInfos = [];
  if (liensSubstancesFallback && liensSubstancesFallback !== "—") {
    const libelleSubstance = obtenirLibelleColonne("Substances_actives", consignes);
    lignesInfos.push(`
      <tr>
        <th scope="row">${echapperHtml(libelleSubstance)}</th>
        <td>${liensSubstancesFallback}</td>
      </tr>
    `);
  }

  conteneur.innerHTML = `
    <h1><strong>${echapperHtml(formaterValeur(nomProduitFallback))}</strong></h1>
    ${htmlTags}
    ${
      lignesInfos.length > 0
        ? `<table class="fiche-table"><tbody>${lignesInfos.join("")}</tbody></table>`
        : ""
    }
    ${tableauUsages}
  `;

  await afficherLiensTelechargement(nomProduitFallback);
  return;
}
  if (!produit) {
  conteneur.innerHTML = `<p>Produit introuvable : <strong>${formaterValeur(nomRecherche)}&&${formaterValeur(usageRecherche)}&&${formaterValeur(cibleRecherche)}</strong>.</p>`;
  return;
  };

  const nomProduit = produit.nom_produit ?? produit.Nom_produit ?? nomRecherche;
  const setClésTags = new Set(clesTags);
  const clesDejaAffichees = new Set(setClésTags);

  // 1. Lignes dans l'ordre exact de consignes.json
  const lignesConsignes = consignes
  .map((objetConsigne) => {
    if (!objetConsigne || typeof objetConsigne !== "object") return "";
    const cle = Object.keys(objetConsigne)[0];
    if (!cle || setClésTags.has(cle) || !(cle in produit)) return "";

    clesDejaAffichees.add(cle);
    const libelle = objetConsigne[cle] ?? cle;

    if (cle === "Substances_actives") {
      return `
        <tr>
          <th scope="row">${echapperHtml(libelle)}</th>
          <td>${construireLiensSubstances(produit, substance, nomProduit)}</td>
        </tr>
      `;
    }

    return `
      <tr>
        <th scope="row">${echapperHtml(libelle)}</th>
        <td>${echapperHtml(formaterValeur(produit[cle]))}</td>
      </tr>
    `;
  })
  .filter(Boolean);

  const lignes = [...lignesConsignes].join("");

  const htmlTags = construireTags(produit, consignes);

  conteneur.innerHTML = `
    <h2>${formaterValeur(nomProduit)}</h2>
    ${htmlTags}
    <table class="fiche-table">
      <tbody>
        ${lignes}
      </tbody>
    </table>
  `;

  await afficherLiensTelechargement(nomProduit);
}

document.addEventListener("DOMContentLoaded", initialiserPageProduit);