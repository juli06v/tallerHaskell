data Nota = Reprobado | Aprobado | Notable | Excelente 
    deriving (Show, Eq, Ord)

clasificar :: Double -> Nota
clasificar n
    | n < 3.0 = Reprobado
    | n < 3.5 = Aprobado
    | n < 4.5 = Notable
    | otherwise = Excelente

data Estudiante = Estudiante
    { codigo :: String
    , nombreEst :: String
    , califs :: [Double]
    } deriving (Show, Eq)

data Materia = Materia
    { nombreMat :: String
    , creditos :: Int
    , estudiantes :: [Estudiante]
    } deriving (Show)

cantidad :: [Double] -> Double
cantidad [] = 0
cantidad (_:xs) = 1 + cantidad xs

promedio :: [Double] -> Double
promedio [] = 0
promedio xs = sum xs / cantidad xs

estaAprobado :: Estudiante -> Bool
estaAprobado est = promedio (califs est) >= 3.0

mejorNota :: Estudiante -> Double
mejorNota est = maximum (califs est)

peorNota :: Estudiante -> Double
peorNota est
    | califs est == [] = 0
    | califs est /= [] = minimum (califs est)

cantidadCalifs :: Estudiante -> Int
cantidadCalifs est = length (califs est)

estudiantesAprobados :: Materia -> [Estudiante]
estudiantesAprobados mat = filter estaAprobado (estudiantes mat)

nombresAprobados :: Materia -> [String]
nombresAprobados mat = sacarNombres (estudiantesAprobados mat)

sacarNombres :: [Estudiante] -> [String]
sacarNombres [] = []
sacarNombres (e:es) = nombreEst e : sacarNombres es

calificacionesValidas :: Estudiante -> [Double]
calificacionesValidas est = filtrarValidas (califs est)

filtrarValidas :: [Double] -> [Double]
filtrarValidas [] = []
filtrarValidas (x:xs)
    | x >= 0 && x <= 5 = x : filtrarValidas xs
    | x < 0 || x > 5 = filtrarValidas xs

tablaPromedios :: Materia -> [(String, Double)]
tablaPromedios mat = construirTabla (estudiantes mat)

construirTabla :: [Estudiante] -> [(String, Double)]
construirTabla [] = []
construirTabla (e:es) =
    (nombreEst e, promedio (califs e)) : construirTabla es

validarCalificacion :: Double -> Either String Double
validarCalificacion n
    | n >= 0 && n <= 5 = Right n
    | n < 0 || n > 5 = Left "Nota invalida"

validarEstudiante :: Estudiante -> Either String Estudiante
validarEstudiante est = validarLista (califs est) est

validarLista :: [Double] -> Estudiante -> Either String Estudiante
validarLista [] est = Right est
validarLista (x:xs) est
    | validarCalificacion x == Left "Nota invalida" = Left "El estudiante tiene notas invalidas"
    | validarCalificacion x /= Left "Nota invalida" = validarLista xs est

agregarCalificacion :: Double -> Estudiante -> Either String Estudiante
agregarCalificacion n est
    | validarCalificacion n == Left "Nota invalida" = Left "No se puede agregar nota invalida"
    | validarCalificacion n /= Left "Nota invalida" =
        Right (Estudiante (codigo est) (nombreEst est) (califs est ++ [n]))

reporteEstudiante :: Estudiante -> String
reporteEstudiante est =
    "Codigo: " ++ codigo est ++
    " Nombre: " ++ nombreEst est ++
    " Promedio: " ++ show (promedio (califs est))