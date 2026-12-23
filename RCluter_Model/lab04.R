load("/home/serzh112263/RLabs/RCluter_Model/income_elec_state.Rdata")

# a

k = kmeans(income_elec_state, 10)
plot(income_elec_state, col = k$cluster)
points(k$centers, col=1:10, pch=8)

# b

k = kmeans(income_elec_state, 10)
plot(income_elec_state, col = k$cluster)
points(k$centers, col=1:10, pch=8)
k = kmeans(income_elec_state, 10)
plot(income_elec_state, col = k$cluster)
points(k$centers, col=1:10, pch=8)
k = kmeans(income_elec_state, 10)
plot(income_elec_state, col = k$cluster)
points(k$centers, col=1:10, pch=8)
set.seed(123)
k = kmeans(income_elec_state, 10, nstart=100, iter.max = 50)
plot(income_elec_state, col = k$cluster)
points(k$centers, col=1:10, pch=8)

# c

wss =numeric(10)
for (i in 1:10) wss[i] = sum(kmeans(income_elec_state, centers=i, nstart = 100, iter.max = 50)$tot.withinss)
plot(1:10, wss, type="b", xlab="Number of Clusters", ylab="Total within-clusters sum of squares")
#k = 4 - лучший вариант

k = kmeans(income_elec_state, 4, nstart=100, iter.max = 50)
plot(income_elec_state, col = k$cluster)
points(k$centers, col=1:4, pch=8)

k = kmeans(income_elec_state, 3, nstart=100, iter.max = 50)
plot(income_elec_state, col = k$cluster)
points(k$centers, col=1:3, pch=8)

k = kmeans(income_elec_state, 5, nstart=100, iter.max = 50)
plot(income_elec_state, col = k$cluster)
points(k$centers, col=1:5, pch=8)

# d

new = log10(income_elec_state)
k = kmeans(new, 10, nstart=100, iter.max = 50)
plot(new, col = k$cluster)
points(k$centers, col=1:10, pch=8)

# e

wss =numeric(10)
for (i in 1:10) wss[i] = sum(kmeans(new, centers=i, nstart = 100, iter.max = 50)$tot.withinss)
plot(1:10, wss, type="b", xlab="Number of Clusters", ylab="Total within-clusters sum of squares")
#после логариыма лучше будет k = 5


# f
head(income_elec_state[order(income_elec_state$income),],3)#понимаем, что тот самый выброс на графике это пуэрто-рико

new <- subset(new, rownames(new) != "PR")

wss =numeric(10)
for (i in 1:10) wss[i] = sum(kmeans(new, centers=i, nstart = 100, iter.max = 50)$tot.withinss)
plot(1:10, wss, type="b", xlab="Number of Clusters", ylab="Total within-clusters sum of squares")
#после оччистки заметно что"локоть" снова в k = 4
# g

library(maps)

km <- kmeans(new,4,nstart = 100, iter.max = 50)
us <- map("state", fill = TRUE, plot = FALSE)

state_names <- sub(":.*$", "", us$names)

state_codes <- setNames(
  c(state.abb, "DC"),
  c(tolower(state.name), "district of columbia")
)

map_order <- unname(state_codes[state_names])
map_color <- km$cluster[map_order]

map(us, col = map_color, fill = TRUE)

dist_mat <- dist(income_elec_state, method = 'euclidean')
hclust_complete <- hclust(dist_mat, method = 'complete')
plot(hclust_complete)

hclust_single<- hclust(dist_mat, method = 'single')
plot(hclust_single)

hclust_centroid <- hclust(dist_mat, method = 'centroid')
plot(hclust_centroid)

hclust_ward <- hclust(dist_mat, method = "ward.D2")
plot(hclust_ward, main = "Ward.D2")

hclust_ward <- hclust(dist_mat, method = "median")
plot(hclust_ward, main = "median")

ks<-4
hclust_avg <- hclust(dist_mat, method = 'average')
groups <- cutree(hclust_avg, k = ks)

us <- map("state", fill = TRUE, plot = FALSE)

state_names <- sub(":.*$", "", us$names)

state_codes <- setNames(
  c(state.abb, "DC"),
  c(tolower(state.name), "district of columbia")
)

map_order <- unname(state_codes[state_names])
map_groups<-unname(groups[map_order])

colors<-hcl.colors(ks, "Dark 3")

map(us, col = colors[map_groups], fill = TRUE, border = "white")
pr <- map("world", regions = "Puerto Rico", fill = TRUE, plot = FALSE)
pr_x <- -70.5 + 2 * (pr$x - mean(pr$range[1:2]))
pr_y <- 27.5 + 2 * (pr$y - mean(pr$range[3:4]))
rect(-74, 26.1, -67, 28.9, border = "grey75")
polygon(pr_x, pr_y, col = colors[groups["PR"]], border = "white")

