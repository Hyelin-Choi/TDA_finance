No <- seq(1:4)
Name <- c("Apple", "Peach", "Banana", "Grape")
Price <- c(500,200,100,50)
Qty <- c(5,2,4,7)
sales <- data.frame(No, Name, Price, Qty)
sales
View(sales)

sales[,2]
sales[,3]
sales$Price
sales$No
sales[1,]


sales[c(1:2),]


subset(sales, Qty>3)
subset(sales, Name=="Apple")
subset(sales, No<3)

sales$Name
subset(sales, Price >=100, select = Name)
subset(sales, No >=2, select = Qty)
subset(sales, Qty >=3, select = c('Name', 'Price'))
