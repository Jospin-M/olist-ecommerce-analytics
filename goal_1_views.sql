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
