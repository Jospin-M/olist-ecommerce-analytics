CREATE VIEW IF NOT EXISTS Goal1DeliveryOrders AS
SELECT d.order_id, o.customer_id,
       date(d.order_purchase_timestamp) AS purchase_date,
       strftime('%w', d.order_purchase_timestamp) AS weekday,
       CASE WHEN d.delivery_punctuality = 'late' THEN 1 ELSE 0 END AS late,
       CAST(julianday(date(d.order_delivered_customer_date)) -
            julianday(date(d.order_estimated_delivery_date)) AS INTEGER) AS days_past_promise
FROM OrderDeliveryPunctuality d
JOIN ordersT o USING (order_id);

CREATE VIEW IF NOT EXISTS Goal1MonthlyDelivery AS
SELECT substr(purchase_date, 1, 7) AS purchase_month,
       COUNT(*) AS eligible_orders, SUM(late) AS late_orders
FROM Goal1DeliveryOrders
GROUP BY purchase_month;

CREATE VIEW IF NOT EXISTS Goal1RegionalDeliveryOrders AS
SELECT d.*, CASE UPPER(TRIM(c.customer_state))
    WHEN 'AC' THEN 'North' WHEN 'AP' THEN 'North' WHEN 'AM' THEN 'North'
    WHEN 'PA' THEN 'North' WHEN 'RO' THEN 'North' WHEN 'RR' THEN 'North' WHEN 'TO' THEN 'North'
    WHEN 'AL' THEN 'Northeast' WHEN 'BA' THEN 'Northeast' WHEN 'CE' THEN 'Northeast'
    WHEN 'MA' THEN 'Northeast' WHEN 'PB' THEN 'Northeast' WHEN 'PE' THEN 'Northeast'
    WHEN 'PI' THEN 'Northeast' WHEN 'RN' THEN 'Northeast' WHEN 'SE' THEN 'Northeast'
    WHEN 'DF' THEN 'Central-West' WHEN 'GO' THEN 'Central-West'
    WHEN 'MT' THEN 'Central-West' WHEN 'MS' THEN 'Central-West'
    WHEN 'ES' THEN 'Southeast' WHEN 'MG' THEN 'Southeast'
    WHEN 'RJ' THEN 'Southeast' WHEN 'SP' THEN 'Southeast'
    WHEN 'PR' THEN 'South' WHEN 'RS' THEN 'South' WHEN 'SC' THEN 'South'
    ELSE 'Unknown' END AS region
FROM Goal1DeliveryOrders d
LEFT JOIN customersT c USING (customer_id);

CREATE VIEW IF NOT EXISTS Goal1RegionalDelivery AS
SELECT region, COUNT(*) AS eligible_orders, SUM(late) AS late_orders
FROM Goal1RegionalDeliveryOrders GROUP BY region;

CREATE VIEW IF NOT EXISTS Goal1WeekdayDeliveryStrata AS
SELECT substr(purchase_date, 1, 7) AS purchase_month, region,
       SUM(weekday = '1') AS monday_orders, SUM(weekday = '0') AS sunday_orders,
       SUM((weekday = '1') * late) AS monday_late,
       SUM((weekday = '0') * late) AS sunday_late
FROM Goal1RegionalDeliveryOrders
WHERE weekday IN ('0', '1')
GROUP BY purchase_month, region;

CREATE VIEW IF NOT EXISTS Goal1LateDeliverySeverity AS
SELECT region, order_id, days_past_promise
FROM Goal1RegionalDeliveryOrders WHERE late = 1;

CREATE VIEW IF NOT EXISTS Goal1CategoryTranslationAudit AS
SELECT p.product_category_name AS source_category,
       COUNT(*) AS products,
       CASE WHEN p.product_category_name IN
                 ('pc_gamer', 'portateis_cozinha_e_preparadores_de_alimentos')
            THEN 'Translated for Goal 1' ELSE 'Unknown category' END AS handling
FROM productsT p
LEFT JOIN product_category_name_translationsT t USING (product_category_name)
WHERE NULLIF(TRIM(t.product_category_name_english), '') IS NULL
GROUP BY p.product_category_name;

CREATE VIEW IF NOT EXISTS Goal1ProductCategories AS
SELECT p.product_id,
       COALESCE(NULLIF(TRIM(t.product_category_name_english), ''),
                CASE p.product_category_name
                  WHEN 'pc_gamer' THEN 'gaming_pc'
                  WHEN 'portateis_cozinha_e_preparadores_de_alimentos'
                    THEN 'portable_kitchen_and_food_preparation'
                END, 'Unknown category') AS category
FROM productsT p
LEFT JOIN product_category_name_translationsT t USING (product_category_name);

CREATE VIEW IF NOT EXISTS Goal1CityCustomers AS
SELECT customer_id, customer_unique_id, customer_city AS city, customer_state AS state
FROM customersT
WHERE (customer_city = 'sao paulo' AND customer_state = 'SP')
   OR (customer_city = 'rio de janeiro' AND customer_state = 'RJ');

CREATE VIEW IF NOT EXISTS Goal1CityOrders AS
SELECT o.order_id, o.order_purchase_timestamp, c.customer_unique_id, c.city, c.state
FROM ordersT o JOIN Goal1CityCustomers c USING (customer_id);

CREATE VIEW IF NOT EXISTS Goal1CityItems AS
SELECT o.*, i.order_item_id, CAST(i.price AS REAL) AS price,
       COALESCE(p.category, 'Unknown category') AS category
FROM Goal1CityOrders o
JOIN order_itemsT i USING (order_id)
LEFT JOIN Goal1ProductCategories p USING (product_id);

CREATE VIEW IF NOT EXISTS Goal1CityCategoryBuyerShares AS
WITH city_population AS (
    SELECT city, state, COUNT(DISTINCT customer_unique_id) AS shoppers
    FROM Goal1CityCustomers GROUP BY city, state
), buyers AS (
    SELECT city, state, category, COUNT(DISTINCT customer_unique_id) AS buyers
    FROM Goal1CityItems WHERE category <> 'Unknown category'
    GROUP BY city, state, category
)
SELECT b.*, c.shoppers, 100.0 * b.buyers / NULLIF(c.shoppers, 0) AS buyer_pct
FROM buyers b JOIN city_population c USING (city, state);

CREATE VIEW IF NOT EXISTS Goal1QuarterlyCityCategoryShares AS
WITH quarters AS (
    SELECT order_id, customer_unique_id, city, state,
           strftime('%Y', order_purchase_timestamp) || '-Q' ||
           (1 + (CAST(strftime('%m', order_purchase_timestamp) AS INTEGER) - 1) / 3) AS quarter
    FROM Goal1CityOrders WHERE date(order_purchase_timestamp) IS NOT NULL
), population AS (
    SELECT city, state, quarter, COUNT(DISTINCT customer_unique_id) AS shoppers
    FROM quarters GROUP BY city, state, quarter
), focus(category) AS (
    VALUES ('health_beauty'), ('watches_gifts'), ('bed_bath_table')
), buyers AS (
    SELECT q.city, q.state, q.quarter, i.category,
           COUNT(DISTINCT q.customer_unique_id) AS buyers
    FROM quarters q JOIN Goal1CityItems i USING (order_id)
    JOIN focus f ON f.category = i.category
    GROUP BY q.city, q.state, q.quarter, i.category
)
SELECT p.*, f.category, COALESCE(b.buyers, 0) AS buyers,
       100.0 * COALESCE(b.buyers, 0) / NULLIF(p.shoppers, 0) AS buyer_pct
FROM population p CROSS JOIN focus f
LEFT JOIN buyers b USING (city, state, quarter, category);

CREATE VIEW IF NOT EXISTS Goal1CityCategorySpending AS
WITH category_totals AS (
    SELECT city, state, category, COUNT(*) AS items, SUM(price) AS merchandise_spending
    FROM Goal1CityItems GROUP BY city, state, category
)
SELECT *, 100.0 * merchandise_spending /
              NULLIF(SUM(merchandise_spending) OVER (PARTITION BY city, state), 0)
              AS spending_pct
FROM category_totals;
