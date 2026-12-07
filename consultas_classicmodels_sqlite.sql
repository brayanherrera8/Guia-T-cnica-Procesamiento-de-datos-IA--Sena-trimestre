-- Guía de Aprendizaje N.° 2 - Punto 2.2
-- Consultas SQL sobre ClassicModels (SQLite, archivo classic.db)

-- Punto 1
SELECT COUNT(*) AS total_empleados
FROM employees;

-- Punto 2
SELECT country AS pais,
       COUNT(*) AS total_clientes
FROM customers
GROUP BY country
ORDER BY total_clientes DESC, pais;

-- Punto 3
SELECT MAX(MSRP) AS msrp_mas_alto,
       MIN(MSRP) AS msrp_mas_bajo
FROM products;

-- Punto 4
SELECT p.checkNumber, c.customerName, p.paymentDate,
       p.amount AS cheque_mayor_valor
FROM payments p
JOIN customers c ON c.customerNumber = p.customerNumber
WHERE p.amount = (SELECT MAX(amount) FROM payments);

-- Punto 5
SELECT MIN(orderDate) AS primer_pedido
FROM orders;

-- Punto 6
SELECT ROUND(AVG(quantityOrdered), 2) AS promedio_unidades,
       MIN(quantityOrdered) AS minimo,
       MAX(quantityOrdered) AS maximo,
       COUNT(*) AS lineas_de_orden
FROM orderdetails;

-- Punto 7
SELECT customerNumber, customerName, country
FROM customers
ORDER BY customerName COLLATE NOCASE ASC;

-- Punto 8
SELECT productLine AS linea_producto,
       MIN(buyPrice) AS precio_minimo,
       MAX(buyPrice) AS precio_maximo,
       ROUND(AVG(buyPrice), 2) AS precio_promedio
FROM products
GROUP BY productLine
HAVING AVG(buyPrice) > 45
ORDER BY precio_promedio DESC;

-- Punto 9
SELECT c.customerName,
       COUNT(p.checkNumber) AS cantidad_pagos,
       ROUND(SUM(p.amount), 2) AS total_pagado,
       ROUND(AVG(p.amount), 2) AS pago_promedio,
       MAX(p.amount) AS pago_mas_alto,
       MIN(p.amount) AS pago_mas_bajo
FROM customers c
JOIN payments p ON p.customerNumber = c.customerNumber
GROUP BY c.customerNumber, c.customerName
HAVING COUNT(p.checkNumber) > 2
ORDER BY total_pagado DESC;

-- Punto 10
SELECT orderNumber,
       COUNT(DISTINCT productCode) AS tipos_productos,
       SUM(quantityOrdered) AS total_unidades,
       ROUND(AVG(priceEach), 2) AS precio_promedio,
       MAX(priceEach) AS precio_maximo,
       MIN(priceEach) AS precio_minimo
FROM orderdetails
GROUP BY orderNumber
HAVING SUM(quantityOrdered) > 500
ORDER BY total_unidades DESC;

-- Punto 11
SELECT p.productCode, p.productName,
       p.productLine, p.quantityInStock
FROM products p
LEFT JOIN orderdetails od ON od.productCode = p.productCode
WHERE od.productCode IS NULL;

-- Punto 12
SELECT c.customerNumber, c.customerName, c.country
FROM customers c
LEFT JOIN payments p ON p.customerNumber = c.customerNumber
WHERE p.customerNumber IS NULL
ORDER BY c.customerName COLLATE NOCASE;

-- Punto 13
SELECT o.orderNumber, o.orderDate, pr.productName,
       od.quantityOrdered, od.priceEach,
       ROUND(od.quantityOrdered * od.priceEach, 2) AS subtotal
FROM orders o
JOIN orderdetails od ON od.orderNumber = o.orderNumber
JOIN products pr ON pr.productCode = od.productCode
ORDER BY o.orderNumber, od.orderLineNumber;

-- Punto 14
SELECT o.city AS ciudad_oficina,
       pl.productLine AS categoria
FROM offices o
CROSS JOIN productlines pl
ORDER BY o.city, pl.productLine;

-- Punto 15
SELECT o.orderNumber, c.customerName,
       e.firstName || ' ' || e.lastName AS vendedor,
       ofi.city AS ciudad_oficina
FROM orders o
JOIN customers c ON c.customerNumber = o.customerNumber
JOIN employees e
  ON e.employeeNumber = CAST(c.salesRepEmployeeNumber AS INTEGER)
JOIN offices ofi ON ofi.officeCode = e.officeCode
WHERE o.status = 'Shipped'
ORDER BY o.orderNumber;

