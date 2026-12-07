// Guía de Aprendizaje N.° 2 - Punto 2.3
// Consultas MongoDB sobre la colección movies (base de datos example_004)
// Ejecutar en mongosh: use example_004

use("example_004");

// Punto 1. Muestra el título y el año de las películas estrenadas en 1994, sin incluir el campo _id. ¿Cuántas películas son?
db.movies.find(
  { year: 1994 },
  { _id: 0, title: 1, year: 1 }
);

db.movies.countDocuments({ year: 1994 });

// Punto 2. Encuentra las películas en las que actúa Tom Hanks.
db.movies.find(
  { cast: "Tom Hanks" },
  { _id: 0, title: 1, year: 1 }
);

db.movies.countDocuments({ cast: "Tom Hanks" });

// Punto 3. Encuentra las películas en las que actúan a la vez Tom Hanks y Meg Ryan.
db.movies.find(
  { cast: { $all: ["Tom Hanks", "Meg Ryan"] } },
  { _id: 0, title: 1, year: 1, genres: 1 }
);

// Punto 4. Encuentra las películas de Science Fiction estrenadas desde el año 2000.
db.movies.find(
  { genres: "Science Fiction", year: { $gte: 2000 } },
  { _id: 0, title: 1, year: 1 }
);

db.movies.countDocuments({ genres: "Science Fiction", year: { $gte: 2000 } });

// Punto 5. Encuentra las películas que sean a la vez de los géneros Science Fiction y Action.
db.movies.find(
  { genres: { $all: ["Science Fiction", "Action"] } },
  { _id: 0, title: 1, year: 1, genres: 1 }
);

db.movies.countDocuments({ genres: { $all: ["Science Fiction", "Action"] } });

// Punto 6. Calcula la cantidad de películas con exactamente dos géneros y la cantidad de películas sin ningún género.
db.movies.countDocuments({ genres: { $size: 2 } });

db.movies.countDocuments({ genres: { $size: 0 } });

// Punto 7. Encuentra las películas cuyo título empieza por “The ”.
db.movies.find(
  { title: /^The / },
  { _id: 0, title: 1, year: 1 }
);

db.movies.countDocuments({ title: /^The / });

// Punto 8. Encuentra las películas con 20 o más actores en el reparto.
db.movies.find(
  { "cast.19": { $exists: true } },
  { _id: 0, title: 1, year: 1, nActores: { $size: "$cast" } }
);

db.movies.countDocuments({ "cast.19": { $exists: true } });

// Punto 9. Encuentra las películas estrenadas desde 2020 en adelante, ordenadas de la más reciente a la más antigua; muestra solo las cinco primeras.
db.movies.find(
  { year: { $gte: 2020 } },
  { _id: 0, title: 1, year: 1 }
).sort({ year: -1, title: 1 }).limit(5);

// Punto 10. Calcula el número de películas por década y ordena los resultados cronológicamente.
db.movies.aggregate([
  { $group: {
      _id: { $multiply: [{ $floor: { $divide: ["$year", 10] } }, 10] },
      total: { $sum: 1 }
  } },
  { $sort: { _id: 1 } }
]);

// Punto 11. Encuentra los diez géneros más frecuentes.
db.movies.aggregate([
  { $unwind: "$genres" },
  { $group: { _id: "$genres", total: { $sum: 1 } } },
  { $sort: { total: -1 } },
  { $limit: 10 }
]);

// Punto 12. Encuentra los diez actores que aparecen en más películas.
db.movies.aggregate([
  { $unwind: "$cast" },
  { $group: { _id: "$cast", peliculas: { $sum: 1 } } },
  { $sort: { peliculas: -1 } },
  { $limit: 10 }
]);

// Punto 13. Encuentra las tres películas con más actores en el reparto.
db.movies.aggregate([
  { $project: { _id: 0, title: 1, year: 1, nActores: { $size: "$cast" } } },
  { $sort: { nActores: -1 } },
  { $limit: 3 }
]);

// Punto 14. Identifica el año con más películas del conjunto de datos.
db.movies.aggregate([
  { $group: { _id: "$year", total: { $sum: 1 } } },
  { $sort: { total: -1 } },
  { $limit: 1 }
]);

// Punto 15. Encuentra los títulos que aparecen repetidos (remakes u homónimas) y muestra los cinco más repetidos con sus años.
db.movies.aggregate([
  { $group: { _id: "$title", veces: { $sum: 1 }, anios: { $push: "$year" } } },
  { $match: { veces: { $gt: 1 } } },
  { $sort: { veces: -1, _id: 1 } },
  { $limit: 5 }
]);

db.movies.aggregate([
  { $group: { _id: "$title", veces: { $sum: 1 } } },
  { $match: { veces: { $gt: 1 } } },
  { $count: "titulos_repetidos" }
]);

// Punto 16. Calcula el promedio de actores por película en cada década. ¿Qué ocurre con la década de 2000 respecto a las demás?
db.movies.aggregate([
  { $group: {
      _id: { $multiply: [{ $floor: { $divide: ["$year", 10] } }, 10] },
      promedioActores: { $avg: { $size: "$cast" } }
  } },
  { $project: { promedioActores: { $round: ["$promedioActores", 2] } } },
  { $sort: { _id: 1 } }
]);

// Punto 17. Encuentra el género más frecuente de cada década. Agrupa primero por (década, género) y luego por década, usando $first después de ordenar.
db.movies.aggregate([
  { $unwind: "$genres" },
  { $group: {
      _id: { decada: { $multiply: [{ $floor: { $divide: ["$year", 10] } }, 10] }, genero: "$genres" },
      total: { $sum: 1 }
  } },
  { $sort: { "_id.decada": 1, total: -1 } },
  { $group: {
      _id: "$_id.decada",
      genero: { $first: "$_id.genero" },
      total: { $first: "$total" }
  } },
  { $sort: { _id: 1 } }
]);

// Punto 18. Encuentra los compañeros de reparto más frecuentes de Tom Hanks, excluyéndolo a él.
db.movies.aggregate([
  { $match: { cast: "Tom Hanks" } },
  { $unwind: "$cast" },
  { $match: { cast: { $ne: "Tom Hanks" } } },
  { $group: { _id: "$cast", peliculasJuntos: { $sum: 1 } } },
  { $sort: { peliculasJuntos: -1, _id: 1 } },
  { $limit: 10 }
]);

// Punto 19. Clasifica las películas por número de actores con $bucket, usando los rangos [0,1), [1,3), [3,6), [6,20) y [20,100), y cuenta cuántas películas hay en cada rango.
db.movies.aggregate([
  { $bucket: {
      groupBy: { $size: "$cast" },
      boundaries: [0, 1, 3, 6, 20, 100],
      default: "100 o más",
      output: { total: { $sum: 1 } }
  } }
]);

// Punto 20. Para cada género, calcula el primer y el último año en que aparece, así como su total de películas. Muestra solo los géneros con más de 500 películas.
db.movies.aggregate([
  { $unwind: "$genres" },
  { $group: {
      _id: "$genres",
      primerAnio: { $min: "$year" },
      ultimoAnio: { $max: "$year" },
      total: { $sum: 1 }
  } },
  { $match: { total: { $gt: 500 } } },
  { $sort: { total: -1 } }
]);

// Punto 21. Usa $facet para obtener en una sola consulta: (a) el total de películas por década, (b) los cinco géneros principales y (c) cuántas películas tienen miniatura (thumbnail).
db.movies.aggregate([
  { $facet: {
      porDecada: [
        { $group: { _id: { $multiply: [{ $floor: { $divide: ["$year", 10] } }, 10] }, total: { $sum: 1 } } },
        { $sort: { _id: 1 } }
      ],
      topGeneros: [
        { $unwind: "$genres" },
        { $group: { _id: "$genres", total: { $sum: 1 } } },
        { $sort: { total: -1 } },
        { $limit: 5 }
      ],
      conMiniatura: [
        { $match: { thumbnail: { $exists: true } } },
        { $count: "total" }
      ]
  } }
]);

// Punto 22. Crea un índice de texto sobre title y extract, y busca las películas que mencionen “alien”, ordenadas por relevancia.
db.movies.createIndex({ title: "text", extract: "text" });

db.movies.find(
  { $text: { $search: "alien" } },
  { _id: 0, title: 1, year: 1, score: { $meta: "textScore" } }
).sort({ score: { $meta: "textScore" } }).limit(10);

db.movies.countDocuments({ $text: { $search: "alien" } });

// Punto 23. Construye una colección actors con un documento por actor que incluya su nombre, número de películas y primer y último año de actividad.
db.movies.aggregate([
  { $unwind: "$cast" },
  { $group: {
      _id: "$cast",
      numPeliculas: { $sum: 1 },
      primerAnio: { $min: "$year" },
      ultimoAnio: { $max: "$year" }
  } },
  { $project: {
      _id: 0, nombre: "$_id",
      numPeliculas: 1, primerAnio: 1, ultimoAnio: 1
  } },
  { $out: "actors" }
]);

db.actors.countDocuments();

db.actors.find({}, { _id: 0 }).sort({ numPeliculas: -1 }).limit(5);

// Punto 24. Usando actors, trae la ficha de Keanu Reeves junto con la lista de títulos de sus películas mediante $lookup.
db.actors.aggregate([
  { $match: { nombre: "Keanu Reeves" } },
  { $lookup: {
      from: "movies",
      localField: "nombre",
      foreignField: "cast",
      as: "peliculas"
  } },
  { $project: {
      _id: 0, nombre: 1, numPeliculas: 1, primerAnio: 1, ultimoAnio: 1,
      titulos: "$peliculas.title"
  } }
]);

// Punto 25. Con $setWindowFields, calcula el acumulado de películas por año desde 1990.
db.movies.aggregate([
  { $match: { year: { $gte: 1990 } } },
  { $group: { _id: "$year", total: { $sum: 1 } } },
  { $setWindowFields: {
      sortBy: { _id: 1 },
      output: {
        acumulado: { $sum: "$total", window: { documents: ["unbounded", "current"] } }
      }
  } }
]);

// Punto 26. Añade a cada película un campo decada calculado a partir de year, usando un pipeline de actualización.
db.movies.updateMany(
  {},
  [ { $set: { decada: { $multiply: [{ $floor: { $divide: ["$year", 10] } }, 10] } } } ]
);

db.movies.find(
  { title: "Forrest Gump" },
  { _id: 0, title: 1, year: 1, decada: 1 }
);

// Punto 27. A las películas sin reparto, añade sinReparto: true; a las que tienen reparto, añade nActores con el tamaño del reparto.
db.movies.updateMany(
  { cast: { $size: 0 } },
  { $set: { sinReparto: true } }
);

db.movies.updateMany(
  { "cast.0": { $exists: true } },
  [ { $set: { nActores: { $size: "$cast" } } } ]
);

db.movies.find(
  { title: { $in: ["Caught", "Forrest Gump"] } },
  { _id: 0, title: 1, year: 1, sinReparto: 1, nActores: 1 }
);

// Punto 28. Añade el género “Clásico” (sin duplicarlo) a todas las películas anteriores a 1930 con $addToSet; luego, quita el género “Silent” de las películas estrenadas desde el año 2000 con $pull.
db.movies.updateMany(
  { year: { $lt: 1930 } },
  { $addToSet: { genres: "Clásico" } }
);

db.movies.countDocuments({ year: { $gte: 2000 }, genres: "Silent" });

db.movies.updateMany(
  { year: { $gte: 2000 } },
  { $pull: { genres: "Silent" } }
);

// Punto 29. Elimina los campos thumbnail, thumbnail_width y thumbnail_height de todas las películas.
db.movies.updateMany(
  {},
  { $unset: { thumbnail: "", thumbnail_width: "", thumbnail_height: "" } }
);

db.movies.countDocuments({ thumbnail: { $exists: true } });

// Punto 30. Elimina las películas que no tengan ni reparto ni géneros y confirma cuántas se borraron.
db.movies.countDocuments({ cast: { $size: 0 }, genres: { $size: 0 } });

db.movies.deleteMany({ cast: { $size: 0 }, genres: { $size: 0 } });

db.movies.countDocuments();

