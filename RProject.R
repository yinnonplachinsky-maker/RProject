#התקנת חבילות 

install.packages("ggplot2")
library(ggplot2)

install.packages("e1071")
library(e1071)

install.packages("dplyr")
library(dplyr)

install.packages("writexl")
library(writexl)

install.packages("readxl")
library(readxl)

#_______________________________________________________________________________________________________

# הגדרת הטבלה והצגתה 

df <- read_excel("D:\\PartB\\wine_quality.xlsx")

colnames(df) <- c("x1_type",
  "x2_fixed_acidity",
  "x3_volatile_acidity",
  "x4_citric_acid",
  "x5_residual_sugar",
  "x6_chlorides",
  "x7_total_sulfur_dioxide",
  "x8_density",
  "x9_pH",
  "x10_alcohol",
  "y_quality")

  View(df)

#_______________________________________________________________________________________________________

# בניית בסיס הנתונים המעודכן 

# פונקציה לחישוב הגבול העליון של Outliers (Q3 + 1.5 * IQR)
get_upper_outlier_bound <- function(x) {
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR_val <- IQR(x, na.rm = TRUE)
  return(Q3 + 1.5 * IQR_val)
}

# פונקציה לחישוב הגבול התחתון של Outliers (Q1 - 1.5 * IQR)
get_lower_outlier_bound <- function(x) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  IQR_val <- IQR(x, na.rm = TRUE)
  return(Q1 - 1.5 * IQR_val)
}

# חישוב גבולות אוטומטיים (1.5*IQR) למשתנים הנדרשים
pH_upper_bound <- get_upper_outlier_bound(df$x9_pH)

density_lower_bound <- get_lower_outlier_bound(df$x8_density)
density_upper_bound <- get_upper_outlier_bound(df$x8_density)

sulfur_dioxide_lower_bound <- get_lower_outlier_bound(df$x7_total_sulfur_dioxide)
sulfur_dioxide_upper_bound <- get_upper_outlier_bound(df$x7_total_sulfur_dioxide)

volatile_acidity_lower_bound <- get_lower_outlier_bound(df$x3_volatile_acidity)
volatile_acidity_upper_bound <- get_upper_outlier_bound(df$x3_volatile_acidity)

updated_df <- df %>%
  filter(
    # 1. pH (x9_pH): נוריד רק את ה-Outliers העליונים (ונשאיר את התחתונים)
    x9_pH <= pH_upper_bound,
    
    # 2. density (x8_density): נוריד את כל ה-Outliers (תחתונים ועליונים)
    x8_density >= density_lower_bound & x8_density <= density_upper_bound,
    
    # 3. sulfur dioxide (x7_total_sulfur_dioxide): נוריד את כל ה-Outliers
    x7_total_sulfur_dioxide >= sulfur_dioxide_lower_bound & x7_total_sulfur_dioxide <= sulfur_dioxide_upper_bound,
    
    # 4. chlorides (x6_chlorides): נוריד רק את אלה שגדולים מ-0.25 (סינון ידני)
    x6_chlorides <= 0.25,
    
    # 5. residual sugar (x5_residual_sugar): נוריד את שתי הרשומות עם ה-Outliers הכי גדולים
    x5_residual_sugar < max(df$x5_residual_sugar) | x5_residual_sugar < max(df$x5_residual_sugar[-which.max(df$x5_residual_sugar)]),
    
    # 6. citric acid (x4_citric_acid): נשמור רק את הערכים שבין 0 (לא כולל) ל-0.7 (כולל)
    x4_citric_acid > 0 & x4_citric_acid <= 0.7,
    
    # 7. volatile acidity (x3_volatile_acidity): מורידים את כל ה-Outliers
    x3_volatile_acidity >= volatile_acidity_lower_bound & x3_volatile_acidity <= volatile_acidity_upper_bound,
    
    # 8. fixed acidity (x2_fixed_acidity): לא מורידים כלום
    TRUE 
  )

#View the new data frame and the col numbers
cat("מספר הרשומות המקורי:", nrow(df),"\n")
cat("מספר הרשומות לאחר הסינון:", nrow(updated_df), "\n")
View(updated_df)

#Create a new XL table
library(writexl) 
write_xlsx(
  x = updated_df, 
  path = "updated_wine_data.xlsx",
  col_names = TRUE,
  format_headers = TRUE
)

file_path <- paste0(getwd(), "/updated_wine_data.xlsx")
print(file_path)

#_______________________________________________________________________________________________________

# חישוב מקדם מתאם
# p-value חישוב

# הגדרת רשימת המשתנים המסבירים
predictors <- c("x2_fixed_acidity", "x3_volatile_acidity", 

                "x4_citric_acid", "x5_residual_sugar", "x6_chlorides", 

                "x7_total_sulfur_dioxide", "x8_density", "x9_pH", "x10_alcohol")


# הרצת המבחן לכל משתנה ושמירת התוצאות בטבלה
cor_results <- lapply(predictors, function(var) {
  test <- cor.test(updated_df[[var]], updated_df$y_quality)

  # החזרת הנתונים לאחר הבדיקה
  data.frame(

    Variable = var,
    Correlation = test$estimate,
    P_Value = test$p.value

  )

})

# איחוד כל התוצאות לטבלה אחת
results_table <- do.call(rbind, cor_results)

# הדפסת התוצאות
print(results_table)

#_______________________________________________________________________________________________________

# הדפסת תרשימי פיזור עבור המשתנים המועמדים להסרה

# יצירת תרשים פיזור לאיכות היין ביחס לחומצה ציטרית
plot(x=updated_df$x4_citric_acid, y=updated_df$y_quality, 
     xlab="Citric Acid", ylab="Wine Quality", col="blue")

# הוספת קו הרגרסיה
abline(lm(updated_df$y_quality ~ updated_df$x4_citric_acid), 
       col="red", lwd=2)

# יצירת תרשים פיזור לאיכות היין ביחס ל-pH

plot(x=updated_df$x9_pH, y=updated_df$y_quality, 

     xlab="pH", ylab="Wine Quality", col="red")


# הוספת קו הרגרסיה
abline(lm(updated_df$y_quality ~ updated_df$x9_pH), 
       col="green", lwd=2)

#_______________________________________________________________________________________________________


# יצירת דאטה-סט חדש ללא המשתנים x4_citric_acid ו-x9_pH שבחרנו להסיר

updated_2_df <- select(updated_df, -x4_citric_acid, -x9_pH)
View (updated_2_df)


#_______________________________________________________________________________________________________

# חלוקת המשתנה המסביר סוכר שאריתי לקטגוריות יבש, חצי יבש ומתוקים

# טעינת הספריות
library(dplyr)
library(ggplot2)


# שאיבת הנתונים מסט הנתונים לאחר שהסרנו ממנו את x4 ואת x9
updated_2_df %>%

  mutate(temp_sugar_category = case_when(
    x5_residual_sugar < 4 ~ "Dry",
    x5_residual_sugar >= 4 & x5_residual_sugar <= 12 ~ "Medium Dry",
    x5_residual_sugar > 12 ~ "Sweets"
  )) %>%

  mutate(temp_sugar_category = factor(temp_sugar_category, 

    levels = c("Dry", "Medium Dry", "Sweets"))) %>%

# הדפסת הבוקספלוט

  ggplot(aes(x = temp_sugar_category, y = x5_residual_sugar, fill = temp_sugar_category)) +
  geom_boxplot(outlier.color = "black", alpha = 0.7) +
  scale_fill_manual(values = c("Dry" = "#D2B48C", "Medium Dry" = "#E1C16E", "Sweets" = "#DAA520")) +
  labs(title = "Distribution of Residual Sugar Values by Category",
       subtitle = "Visualizing the actual residual sugar values within each defined group",
       x = "Sugar Category",
       y = "Residual Sugar (x5) Value") +
  theme_minimal() +
  theme(legend.position = "none")

  # אחרי שהתרשמנו שיש להחליף את משתנה הסוכר השאריתי במשתנה קטגוריאלי, נעשה זאת, נייצר סט נתונים חדש 


updated_3_df <- updated_2_df %>%
  mutate(x_sugar_category = case_when(
    x5_residual_sugar < 4 ~ "Dry",
    x5_residual_sugar >= 4 & x5_residual_sugar <= 12 ~ "Medium Dry",
    x5_residual_sugar > 12 ~ "Sweets"
  )) %>%
  mutate(x_sugar_category = factor(x_sugar_category, 
     levels = c("Dry", "Medium Dry", "Sweets"))) %>%

  # הסרת המשתנה המספרי המקורי
  select(-x5_residual_sugar) %>% 
  
  # הזזת y_quality לסוף הטבלה (כך שכל השאר יהיו לפניו)
  relocate(y_quality, .after = last_col())

# הצגת התוצאה
names(updated_3_df)
View(updated_3_df)

#_______________________________________________________________________________________________________

# בחינת הקשר בין חומציות קבועה לבין איכות היין בתרשים פיזור

library(ggplot2)

ggplot(updated_3_df, aes(x = x2_fixed_acidity, y = y_quality)) +

  geom_point(color = "steelblue", alpha = 0.5) +
  geom_smooth(method = "lm", color = "darkred", se = FALSE) + 
  labs(title = "How Fixed Acidity affects Wine Quality",

       x = "Fixed Acidity (x2)",
       y = "Quality (y)") +

  theme_minimal()

# בחינת הקשר בין חומציות נדיפה לבין איכות היין בתרשים פיזור

library(ggplot2)

ggplot(updated_3_df, aes(x = x3_volatile_acidity, y = y_quality)) +

  geom_point(color = "green", alpha = 0.5) +
  geom_smooth(method = "lm", color = "red", se = FALSE) + 
  labs(title = "How Volatile Acidity affects Wine Quality",

       x = "Volatile Acidity (x3)",
       y = "Quality (y)") +

  theme_minimal()

# בחינת הקשר בין אלכוהול לבין איכות היין בתרשים פיזור

  library(ggplot2)

ggplot(updated_3_df, aes(x = x10_alcohol, y = y_quality)) +

  geom_point(color = "purple", alpha = 0.5) +
  geom_smooth(method = "lm", color = "black", se = FALSE) + 
  labs(title = "How Alcohol affects Wine Quality",

       x = "Alcohol (x10)",
       y = "Quality (y)") +

  theme_minimal()

  #_______________________________________________________________________________________________________

# יצירת משתני דמה

library(dplyr)

# יצירת הדאטה-סט החדש עם המשתנים הבינאריים
updated_4_df <- updated_3_df %>%
  mutate(
    # יצירת משתנה בינארי עבור Dry
    x_is_dry = ifelse(x_sugar_category == "Dry", 1, 0),
    
    # יצירת משתנה בינארי עבור Medium Dry
    x_is_medium_dry = ifelse(x_sugar_category == "Medium Dry", 1, 0)
  ) %>%

  # הסרת המשתנה הקטגוריאלי המקורי (כי פירקנו אותו למשתנים בינאריים)
  select(-x_sugar_category) %>%
  # דאגה לכך ש-y_quality יישאר המשתנה האחרון בטבלה
  relocate(y_quality, .after = last_col())

# בדיקת המבנה החדש
names(updated_4_df)
head(updated_4_df)
View(updated_4_df)

  #_______________________________________________________________________________________________________

# בדיקת משתנה אינטרקציה בין אלכוהול וסוג היין לאיכות היין

library(ggplot2)

# יצירת הגרף המעודכן
ggplot(updated_4_df, aes(x = x10_alcohol, y = y_quality, color = x1_type)) +

  geom_point(alpha = 1, size = 2) +
  # קווי רגרסיה נפרדים לכל סוג יין
  geom_smooth(method = "lm", se = FALSE, size = 1.2) +
  # התאמת צבעים: אפור ליין לבן ואדום ליין אדום
  scale_color_manual(values = c("white" = "gray20", "red" = "darkred"),
                     labels = c("white" = "White Wine", "red" = "Red Wine")) +
  # כותרות
  labs(title = "Alcohol Content vs. Wine Quality",
       subtitle = "Comparison by wine type (Red vs. White)",
       x = "Alcohol Percentage (x10)",
       y = "Quality Score (y)",
       color = "Wine Type") +
  # מעבר לרקע לבן נקי
  theme_minimal() +
  theme(
    panel.grid.minor = element_blank(), 
    legend.position = "bottom"
  )

  # אהבנו את מה שראינו, אנחנו נכלול את משתנה אינטרקציה זה - אלכוהול וסוג היין

  #_______________________________________________________________________________________________________


# בדיקת משתנה אינטרקציה בין קטגוריית החומציה ציטרית וחומציות נדיפה לאיכות היין

library(dplyr)

# יצירת דאטה-סט שכולל את x4 לצורך בדיקת האינטראקציה
interaction_citric_acid_vs_volatile_acid_df <- updated_df %>%
  # ביצוע אותם סינונים ושינויים שעשינו עד כה
  mutate(
    x_is_dry = ifelse(x5_residual_sugar < 4, 1, 0),
    x_is_medium_dry = ifelse(x5_residual_sugar >= 4 & x5_residual_sugar <= 12, 1, 0)) %>%

  # אנחנו משאירים את x3 וגם את x4
  select(x1_type, x2_fixed_acidity, x3_volatile_acidity, x4_citric_acid, x_is_dry, x_is_medium_dry,
  x6_chlorides, x7_total_sulfur_dioxide, x8_density, x10_alcohol, y_quality)

  # הוספת המשתנה הקטגוריאלי של חומצה ציטרית ל-interaction_citric_acid_vs_volatile_acid_df
interaction_citric_acid_vs_volatile_acid_df <- interaction_citric_acid_vs_volatile_acid_df %>%
  mutate(x4_citric_category = case_when(
    x4_citric_acid <= 0.23 ~ "Low",
    x4_citric_acid > 0.23 & x4_citric_acid <= 0.46 ~ "Medium",
    x4_citric_acid > 0.46 ~ "High"
  )) %>%
  # הפיכת המשתנה לפקטור עם סדר לוגי (נמוך -> בינוני -> גבוה)
  mutate(x4_citric_category = factor(x4_citric_category, 
 levels = c("Low", "Medium", "High")))

  # הזזת y_quality לסוף הטבלה (כך שכל השאר יהיו לפניו)
  relocate(y_quality, .after = last_col())

# בדיקה שהעמודה נוספה וחלוקת הערכים
table(interaction_citric_acid_vs_volatile_acid_df$x4_citric_category)
View(interaction_citric_acid_vs_volatile_acid_df)

# יצירת תרשים פיזור עם קווי רגרסיה לפי קטגוריית החומצה הציטרית

library(ggplot2)

ggplot(interaction_citric_acid_vs_volatile_acid_df, 
       aes(x = x3_volatile_acidity, y = y_quality, color = x4_citric_category)) +

  # הוספת הנקודות 
  geom_point(alpha = 1, size = 1.5) +

  # הוספת קווי רגרסיה נפרדים לכל קטגוריה
  geom_smooth(method = "lm", se = FALSE, size = 1.2) +

  # בחירת צבעים ברורים לכל קטגוריה
  scale_color_manual(values = c("Low" = "#56B4E9",    # כחול בהיר

          "Medium" = "#E69F00", # כתום

          "High" = "#D55E00")) + # אדום-חום

  # כותרות ועיצוב
  labs(title = "Effect of Volatile Acidity on Quality by Citric Acid Levels",

       subtitle = "Comparing regression slopes for Low, Medium, and High Citric Acid",
       x = "Volatile Acidity (x3)",
       y = "Wine Quality (y)",
       color = "Citric Acid Category") +

  theme_minimal() +

  theme(legend.position = "bottom")

    # אהבנו את מה שראינו, אנחנו נכלול את משתנה אינטרקציה זה - חומצה ציטרית ונדיפה

  #_______________________________________________________________________________________________________

# בדיקת האינטרקציה בין דרגת חומציות וקטגוריית הסוכר לבין איכות היין

    library(dplyr)

    # יצירת דאטה-סט חדש (נקרא לו למשל updated_5_df)
    # שלוקח את כל העמודות מ-updated_3_df ומוסיף את ה-pH
    interaction_pH_sugar_category_df <- updated_3_df %>%
      mutate(x9_pH = updated_df$x9_pH) %>%
      # דאגה לכך ש-y_quality יישאר בסוף (העמודה הימנית ביותר)
      relocate(y_quality, .after = last_col())

    # בדיקת המבנה החדש
    View (interaction_pH_sugar_category_df)

    library(ggplot2)

# יצירת תרשים פיזור עם קווי רגרסיה לפי קטגוריית הסוכר
ggplot(interaction_pH_sugar_category_df, 
       aes(x = x9_pH, y = y_quality, color = x_sugar_category)) +
  
  geom_point(alpha = 1, size = 1.8) +
  
  # הוספת קווי רגרסיה ליניאריים נפרדים לכל קטגוריה
  geom_smooth(method = "lm", se = FALSE, size = 1.3) +
  
  scale_color_brewer(palette = "Set1") +
  
  # כותרות והגדרות צירים
  labs(title = "The Impact of pH on Wine Quality by Sugar Category",
       subtitle = "Checking for interaction between acidity (pH) and sugar levels",
       x = "pH Level (Acidity)",
       y = "Quality Score",
       color = "Sugar Category") +
  
  # רקע לבן ונקי
  theme_minimal() +
  theme(legend.position = "bottom")

  #_______________________________________________________________________________________________________

# יצירת משתני האינטרקציה כעמודות בדאטה סט המעודכן ביותר שלנו

  library(dplyr)

# יצירת הדאטה-סט החדש updated_5_df
updated_5_df <- updated_4_df %>%

  mutate(
    # 1. אינטראקציה: סוג יין (לבן=1, אדום=0) כפול אלכוהול
    # הערה: בחרתי בלבן כ-1, כך שהמשתנה מייצג את תוספת האלכוהול ביין לבן
    x_type_alcohol_interaction = ifelse(x1_type == "white", 1, 0) * x10_alcohol,
    
    # 2. אינטראקציה: חומצה ציטרית (מ-updated_df) כפול חומציות נדיפה (מ-updated_4)
    x_citric_volatile_acid_interaction = updated_df$x4_citric_acid * x3_volatile_acidity,
    
    # 3. אינטראקציה: סוכר (מ-updated_3_df) כפול pH (מ-updated_df)
    x_residual_sugar_pH_interaction = updated_2_df$x5_residual_sugar * updated_df$x9_pH
  ) %>%
  # סידור מחדש: העברת y_quality לסוף הטבלה
  relocate(y_quality, .after = last_col())

# בדיקת התוצאה
View(updated_5_df)

  #_______________________________________________________________________________________________________

# חישוב מדדי הביצוע AIC, BIC, R^2adj

# הרצת מודל הרגרסיה המלא
final_model <- lm(y_quality ~ ., data = updated_5_df)

#  חילוץ המדדים
model_summary <- summary(final_model)

# יצירת טבלה מרכזת למדדים
model_metrics <- data.frame(
  Metric = c("Adjusted R-squared", "AIC", "BIC"),
  Value = c(model_summary$adj.r.squared, AIC(final_model), BIC(final_model))
)

# הצגת התוצאות
print(model_metrics)

  #_______________________________________________________________________________________________________

# השוואה בין מודלים באמצעות קריטריון להשוואה R^2adj

# ________________________________________רגרסיה לאחור

#____________________ איטרציה ראשונה

# חילוץ רשימת כל המשתנים המסבירים שנכנסו למודל המלא
all_predictors <- attr(terms(final_model), "term.labels")

# שמירת ה-Adjusted R2 של המודל המלא (נקודת הייחוס שלנו)
baseline_adj_r2 <- summary(final_model)$adj.r.squared

# לולאה שעוברת על כל משתנה ומחשבת את המודל בלעדיו
backward_iteration_results <- lapply(all_predictors, function(var_to_remove) {
  
  # יצירת נוסחה חדשה ללא המשתנה הנוכחי
  # הפונקציה update מאפשרת לשנות את המודל בקלות
  reduced_model <- update(final_model, as.formula(paste(". ~ . -", var_to_remove)))
  
  # שליפת ה-Adjusted R2 של המודל המצומצם
  adj_r2_val <- summary(reduced_model)$adj.r.squared
  
  # החזרת התוצאה כדאטה-פריים
  data.frame(
    Removed_Variable = var_to_remove,
    New_Adjusted_R2 = adj_r2_val,
    Difference = adj_r2_val - baseline_adj_r2
  )
})

# איחוד כל התוצאות לטבלה אחת וסידור מהגבוה לנמוך
results_table <- do.call(rbind, backward_iteration_results)
results_table <- results_table[order(results_table$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות
cat("Adjusted R^2 of the Full Model (Baseline):", baseline_adj_r2, "\n\n")
print(results_table)

# קיבלנו שיש להוריד את חומציות קבועה כלומר את x2_fixed_acidity

#____________________ איטרציה שנייה

# הגדרת המודל החדש (ללא x2_fixed_acidity) כבסיס לאיטרציה הנוכחית
# המודל הזה הופך להיות ה-Baseline החדש שלנו
model_step_2_backward <- update(final_model, . ~ . - x2_fixed_acidity)

# חילוץ רשימת המשתנים שנותרו במודל (לאחר הסרת x2)
remaining_predictors <- attr(terms(model_step_2_backward), "term.labels")

# שמירת ה-Adjusted R2 של המודל הנוכחי (ללא x2) כנקודת ייחוס
baseline_adj_r2_step2 <- summary(model_step_2_backward)$adj.r.squared

# לולאה לביצוע איטרציה שנייה - בדיקת הסרה של כל אחד מהמשתנים הנותרים
backward_iteration_2 <- lapply(remaining_predictors, function(var_to_remove) {
  
  # יצירת המודל ללא המשתנה הנבחר
  reduced_model <- update(model_step_2_backward
, as.formula(paste(". ~ . -", var_to_remove)))
  
  # שליפת ה-Adjusted R2
  adj_r2_val <- summary(reduced_model)$adj.r.squared
  
  data.frame(
    Removed_Variable = var_to_remove,
    New_Adjusted_R2 = adj_r2_val,
    Difference = adj_r2_val - baseline_adj_r2_step2
  )
})

# איחוד וסידור התוצאות מהגבוה לנמוך
results_table_step2 <- do.call(rbind, backward_iteration_2)
results_table_step2 <- results_table_step2[order(results_table_step2$New_Adjusted_R2, decreasing = TRUE), ]

# 6. הצגת התוצאות למשתמש
cat("--- Iteration 2 ---\n")
cat("Baseline Adjusted R^2 (Model without x2):", baseline_adj_r2_step2, "\n\n")
print(results_table_step2)

# קיבלנו שיש להוריד את משתנה האינטרקציה בין חומצה ציטרית לבין חומצה נדיפה

#____________________ איטרציה שלישית

# הגדרת המודל החדש כבסיס (ללא x2 וללא אינטראקציית חומצה ציטרית/נדיפה)
model_step_3_backward <- update(model_step_2_backward, . ~ . - x_citric_volatile_acid_interaction)

# חילוץ רשימת המשתנים שנותרו במודל לאחר ההסרות
remaining_predictors_step3 <- attr(terms(model_step_3_backward), "term.labels")

# שמירת ה-Adjusted R^2 של המודל הנוכחי כנקודת ייחוס חדשה
baseline_adj_r2_step3 <- summary(model_step_3_backward)$adj.r.squared

# לולאה לביצוע איטרציה שלישית - בחינת הסרת כל משתנה שנותר
backward_iteration_3 <- lapply(remaining_predictors_step3, function(var_to_remove) {
  
  # יצירת מודל מצומצם ללא המשתנה הספציפי
  reduced_model <- update(model_step_3_backward
, as.formula(paste(". ~ . -", var_to_remove)))
  
  # חישוב ה-Adjusted R^2 של המודל המצומצם
  adj_r2_val <- summary(reduced_model)$adj.r.squared
  
  data.frame(
    Removed_Variable = var_to_remove,
    New_Adjusted_R2 = adj_r2_val,
    Difference = adj_r2_val - baseline_adj_r2_step3
  )
})

# 5. איחוד כל התוצאות לטבלה אחת וסידור מהגבוה לנמוך
results_table_step3 <- do.call(rbind, backward_iteration_3)
results_table_step3 <- results_table_step3[order(results_table_step3$New_Adjusted_R2, decreasing = TRUE), ]

# 6. הצגת התוצאות
cat("--- Iteration 3 ---\n")
cat("Baseline Adjusted R^2 (Model without x2 and interaction):", baseline_adj_r2_step3, "\n\n")
print(results_table_step3)

# קיבלנו שאין עוד משתנים להסיר מהמודל על פי רגרסיה לאחור
# כלומר model_step_3_backward הוא המודל הסופי ברגרסיה לאחור, נדפיס את הסיכום שלו:

#  חילוץ המדדים
model_step_3_summary <- summary(model_step_3_backward)

# הצגת התוצאות
print(model_step_3_summary)

# ________________________________________רגרסיה לפנים 

#____________________ איטרציה ראשונה

# חילוץ רשימת כל המשתנים המסבירים הפוטנציאליים מתוך הדאטה-סט
# אנחנו מוציאים את y_quality כי הוא המשתנה התלוי
candidate_predictors <- setdiff(names(updated_5_df), "y_quality")

# 2. הגדרת מודל החותך, הכולל חותך בלבד)
# זהו מודל שבו אנו מנבאים את האיכות רק לפי הממוצע שלה
null_model <- lm(y_quality ~ 1, data = updated_5_df)
baseline_adj_r2_forward <- summary(null_model)$adj.r.squared 

# לולאה שעוברת על כל המשתנים ובודקת את התרומה של כל אחד בנפרד
forward_iteration_1 <- lapply(candidate_predictors, function(var_to_add) {
  
  # בניית מודל עם משתנה אחד בלבד
  formula_to_test <- as.formula(paste("y_quality ~", var_to_add))
  current_model <- lm(formula_to_test, data = updated_5_df)
  
  # שליפת ה-Adjusted R2
  adj_r2_val <- summary(current_model)$adj.r.squared
  
  data.frame(
    Variable_Added = var_to_add,
    New_Adjusted_R2 = adj_r2_val,
    Improvement = adj_r2_val - baseline_adj_r2_forward
  )
})

# איחוד התוצאות וסידורן מהגבוה לנמוך
forward_results_table <- do.call(rbind, forward_iteration_1)
forward_results_table <- forward_results_table[order(forward_results_table$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות
cat("--- Forward Selection: Iteration 1 ---\n")
cat("Starting from Intercept-only model (Adj R^2 = 0)\n\n")
print(forward_results_table)


# קיבלנו שהמשתנה המסביר אותו נרצה להכניס ראשון למודל הוא אלכוהול

#____________________ איטרציה שנייה

# הגדרת המשתנה שכבר נבחר והמשתנים שנותרו לבדיקה
fixed_predictor <- "x10_alcohol"
all_candidates <- setdiff(names(updated_5_df), c("y_quality", fixed_predictor))

# בניית מודל הבסיס (המודל מהאיטרציה הקודמת) ושמירת ה-Adjusted R2 שלו
model_step_1 <- lm(as.formula(paste("y_quality ~", fixed_predictor)), data = updated_5_df)
baseline_adj_r2_forward_2 <- summary(model_step_1)$adj.r.squared

# לולאה שבודקת הוספה של כל אחד מהמשתנים הנותרים למודל הקיים
forward_iteration_2 <- lapply(all_candidates, function(var_to_add) {
  
  # יצירת נוסחה הכוללת את אלכוהול + המשתנה החדש
  formula_to_test <- as.formula(paste("y_quality ~", fixed_predictor, "+", var_to_add))
  current_model <- lm(formula_to_test, data = updated_5_df)
  
  # שליפת ה-Adjusted R2
  adj_r2_val <- summary(current_model)$adj.r.squared
  
  data.frame(
    Variable_Added = var_to_add,
    New_Adjusted_R2 = adj_r2_val,
    Improvement = adj_r2_val - baseline_adj_r2_forward_2
  )
})

# איחוד התוצאות וסידורן מהגבוה לנמוך
forward_results_step2 <- do.call(rbind, forward_iteration_2)
forward_results_step2 <- forward_results_step2[order(forward_results_step2$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות
cat("--- Forward Selection: Iteration 2 ---\n")
cat("Baseline Model: y_quality ~ x10_alcohol (Adj R^2 =", round(baseline_adj_r2_forward_2, 4), ")\n\n")
print(forward_results_step2)

# קיבלנו שהמשתנה המסביר אותו נרצה להכניס שני למודל הוא x3_volatile_acidity

#____________________ איטרציה שלישית

# הגדרת המשתנים שכבר נבחרו (אלכוהול וחומציות נדיפה)
fixed_predictors <- c("x10_alcohol", "x3_volatile_acidity")

# זיהוי המשתנים שנותרו לבדיקה מתוך הדאטה-סט המעודכן ביותר
# מוציאים את המשתנה התלוי ואת המשתנים שכבר בתוך המודל
all_candidates <- setdiff(names(updated_5_df), c("y_quality", fixed_predictors))

# בניית מודל הבסיס (המנצח מהאיטרציה השנייה) ושמירת ה-Adjusted R^2 שלו
# הנוסחה: y_quality ~ x10_alcohol + x3_volatile_acidity
formula_base <- as.formula(paste("y_quality ~", paste(fixed_predictors, collapse = " + ")))
model_step_2_backward <- lm(formula_base, data = updated_5_df)
baseline_adj_r2_forward_3 <- summary(model_step_2_backward)$adj.r.squared

# לולאה לבחינת הוספת המשתנה השלישי
forward_iteration_3 <- lapply(all_candidates, function(var_to_add) {
  
  # שימוש ב-update כדי להוסיף את המשתנה החדש למודל הקיים
  current_model <- update(model_step_2_backward
, as.formula(paste(". ~ . +", var_to_add)))
  
  # שליפת ה-Adjusted R^2
  adj_r2_val <- summary(current_model)$adj.r.squared
  
  data.frame(
    Variable_Added = var_to_add,
    New_Adjusted_R2 = adj_r2_val,
    Improvement = adj_r2_val - baseline_adj_r2_forward_3
  )
})

# איחוד התוצאות וסידורן מהגבוה לנמוך
forward_results_step3 <- do.call(rbind, forward_iteration_3)
forward_results_step3 <- forward_results_step3[order(forward_results_step3$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות למשתמש
cat("--- Forward Selection: Iteration 3 ---\n")
cat("Baseline Model: y_quality ~", paste(fixed_predictors, collapse = " + "), "\n")
cat("Baseline Adj R^2:", round(baseline_adj_r2_forward_3, 4), "\n\n")
print(forward_results_step3)

# קיבלנו שהמשתנה המסביר אותו נרצה להכניס שלישי למודל הוא x8_density

#____________________ איטרציה רביעית

# הגדרת המשתנים שכבר נבחרו (אלכוהול, חומציות נדיפה וצפיפות)
fixed_predictors <- c("x10_alcohol", "x3_volatile_acidity", "x8_density")

# זיהוי המשתנים שנותרו לבדיקה
all_candidates <- setdiff(names(updated_5_df), c("y_quality", fixed_predictors))

# בניית מודל הבסיס (המנצח מהאיטרציה השלישית) ושמירת ה-Adjusted R^2 שלו
# הנוסחה: y_quality ~ x10_alcohol + x3_volatile_acidity + x8_density
formula_base <- as.formula(paste("y_quality ~", paste(fixed_predictors, collapse = " + ")))
model_step_3 <- lm(formula_base, data = updated_5_df)
baseline_adj_r2_forward_4 <- summary(model_step_3)$adj.r.squared

# לולאה לבחינת הוספת המשתנה הרביעי
forward_iteration_4 <- lapply(all_candidates, function(var_to_add) {
  
  # הוספת המשתנה החדש למודל הקיים
  current_model <- update(model_step_3
, as.formula(paste(". ~ . +", var_to_add)))
  
  # שליפת ה-Adjusted R^2
  adj_r2_val <- summary(current_model)$adj.r.squared
  
  data.frame(
    Variable_Added = var_to_add,
    New_Adjusted_R2 = adj_r2_val,
    Improvement = adj_r2_val - baseline_adj_r2_forward_4
  )
})

# איחוד התוצאות וסידורן מהגבוה לנמוך
forward_results_step4 <- do.call(rbind, forward_iteration_4)
forward_results_step4 <- forward_results_step4[order(forward_results_step4$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות
cat("--- Forward Selection: Iteration 4 ---\n")
cat("Baseline Model: y_quality ~", paste(fixed_predictors, collapse = " + "), "\n")
cat("Baseline Adj R^2:", round(baseline_adj_r2_forward_4, 4), "\n\n")
print(forward_results_step4)

# קיבלנו שהמשתנה המסביר אותו נרצה להכניס רביעי למודל הוא x2_fixed_acidity

#____________________ איטרציה חמישית

# הגדרת המשתנים שכבר נבחרו
fixed_predictors <- c("x10_alcohol", "x3_volatile_acidity", "x8_density", "x2_fixed_acidity")

# זיהוי המשתנים שנותרו לבדיקה
all_candidates <- setdiff(names(updated_5_df), c("y_quality", fixed_predictors))

# בניית מודל הבסיס (המנצח מהאיטרציה הרביעית) ושמירת ה-Adjusted R^2 שלו
formula_base <- as.formula(paste("y_quality ~", paste(fixed_predictors, collapse = " + ")))
model_step_4 <- lm(formula_base, data = updated_5_df)
baseline_adj_r2_forward_5 <- summary(model_step_4)$adj.r.squared

# לולאה לבחינת הוספת המשתנה החמישי
forward_iteration_5 <- lapply(all_candidates, function(var_to_add) {
  
  # הוספת המשתנה החדש למודל הקיים
  current_model <- update(model_step_4, as.formula(paste(". ~ . +", var_to_add)))
  
  # שליפת ה-Adjusted R^2
  adj_r2_val <- summary(current_model)$adj.r.squared
  
  data.frame(
    Variable_Added = var_to_add,
    New_Adjusted_R2 = adj_r2_val,
    Improvement = adj_r2_val - baseline_adj_r2_forward_5
  )
})

# איחוד התוצאות וסידורן מהגבוה לנמוך
forward_results_step5 <- do.call(rbind, forward_iteration_5)
forward_results_step5 <- forward_results_step5[order(forward_results_step5$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות
cat("--- Forward Selection: Iteration 5 ---\n")
cat("Baseline Model: y_quality ~", paste(fixed_predictors, collapse = " + "), "\n")
cat("Baseline Adj R^2:", round(baseline_adj_r2_forward_5, 4), "\n\n")
print(forward_results_step5)

# קיבלנו שהמשתנה המסביר אותו נרצה להכניס חמישי למודל הוא x1_type

#____________________ איטרציה שישית

# הגדרת המשתנים שכבר נבחרו (חמישה משתנים)
fixed_predictors <- c("x10_alcohol", "x3_volatile_acidity", "x8_density", "x2_fixed_acidity", "x1_type")

# זיהוי המשתנים שנותרו לבדיקה
all_candidates <- setdiff(names(updated_5_df), c("y_quality", fixed_predictors))

# בניית מודל הבסיס (המנצח מהאיטרציה החמישית) ושמירת ה-Adjusted R^2 שלו
formula_base <- as.formula(paste("y_quality ~", paste(fixed_predictors, collapse = " + ")))
model_step_5 <- lm(formula_base, data = updated_5_df)
baseline_adj_r2_forward_6 <- summary(model_step_5)$adj.r.squared

# לולאה לבחינת הוספת המשתנה השישי
forward_iteration_6 <- lapply(all_candidates, function(var_to_add) {
  
  # הוספת המשתנה החדש למודל הקיים
  current_model <- update(model_step_5, as.formula(paste(". ~ . +", var_to_add)))
  
  # שליפת ה-Adjusted R^2
  adj_r2_val <- summary(current_model)$adj.r.squared
  
  data.frame(
    Variable_Added = var_to_add,
    New_Adjusted_R2 = adj_r2_val,
    Improvement = adj_r2_val - baseline_adj_r2_forward_6
  )
})

# איחוד התוצאות וסידורן מהגבוה לנמוך
forward_results_step6 <- do.call(rbind, forward_iteration_6)
forward_results_step6 <- forward_results_step6[order(forward_results_step6$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות
cat("--- Forward Selection: Iteration 6 ---\n")
cat("Baseline Model: y_quality ~", paste(fixed_predictors, collapse = " + "), "\n")
cat("Baseline Adj R^2:", round(baseline_adj_r2_forward_6, 4), "\n\n")
print(forward_results_step6)

# קיבלנו שהמשתנה המסביר אותו נרצה להכניס שישי למודל הוא x_residual_sugar_pH_interaction

#____________________ איטרציה שביעית

# הגדרת המשתנים שכבר נבחרו (שישה משתנים)
fixed_predictors <- c("x10_alcohol", "x3_volatile_acidity", "x8_density", 
                      "x2_fixed_acidity", "x1_type", "x_residual_sugar_pH_interaction")

# זיהוי המשתנים שנותרו לבדיקה ב-updated_5_df
all_candidates <- setdiff(names(updated_5_df), c("y_quality", fixed_predictors))

# בניית מודל הבסיס (המנצח מהאיטרציה השישית) ושמירת ה-Adjusted R^2 שלו
formula_base <- as.formula(paste("y_quality ~", paste(fixed_predictors, collapse = " + ")))
model_step_6 <- lm(formula_base, data = updated_5_df)
baseline_adj_r2_forward_7 <- summary(model_step_6)$adj.r.squared

# לולאה לבחינת הוספת המשתנה השביעי
forward_iteration_7 <- lapply(all_candidates, function(var_to_add) {
  
  # הוספת המשתנה החדש למודל הקיים
  current_model <- update(model_step_6, as.formula(paste(". ~ . +", var_to_add)))
  
  # שליפת ה-Adjusted R^2
  adj_r2_val <- summary(current_model)$adj.r.squared
  
  data.frame(
    Variable_Added = var_to_add,
    New_Adjusted_R2 = adj_r2_val,
    Improvement = adj_r2_val - baseline_adj_r2_forward_7
  )
})

# איחוד התוצאות וסידורן מהגבוה לנמוך
forward_results_step7 <- do.call(rbind, forward_iteration_7)
forward_results_step7 <- forward_results_step7[order(forward_results_step7$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות
cat("--- Forward Selection: Iteration 7 ---\n")
cat("Baseline Model Complexity: 6 Predictors\n")
cat("Baseline Adj R^2:", round(baseline_adj_r2_forward_7, 5), "\n\n")
print(forward_results_step7)

# קיבלנו שהמשתנה המסביר אותו נרצה להכניס שביעי למודל הוא x6_chlorides

#____________________ איטרציה שמינית

# הגדרת המשתנים שכבר נבחרו (שבעה משתנים)
fixed_predictors <- c("x10_alcohol", "x3_volatile_acidity", "x8_density", 
                      "x2_fixed_acidity", "x1_type", "x_residual_sugar_pH_interaction",
                      "x6_chlorides")

# זיהוי המשתנים שנותרו לבדיקה ב-updated_5_df
all_candidates <- setdiff(names(updated_5_df), c("y_quality", fixed_predictors))

# בניית מודל הבסיס (המנצח מהאיטרציה השביעית) ושמירת ה-Adjusted R^2 שלו
formula_base <- as.formula(paste("y_quality ~", paste(fixed_predictors, collapse = " + ")))
model_step_7 <- lm(formula_base, data = updated_5_df)
baseline_adj_r2_forward_8 <- summary(model_step_7)$adj.r.squared

# לולאה לבחינת הוספת המשתנה השמיני
forward_iteration_8 <- lapply(all_candidates, function(var_to_add) {
  
  # הוספת המשתנה החדש למודל הקיים באמצעות update
  current_model <- update(model_step_7, as.formula(paste(". ~ . +", var_to_add)))
  
  # שליפת ה-Adjusted R^2
  adj_r2_val <- summary(current_model)$adj.r.squared
  
  data.frame(
    Variable_Added = var_to_add,
    New_Adjusted_R2 = adj_r2_val,
    Improvement = adj_r2_val - baseline_adj_r2_forward_8
  )
})

# איחוד התוצאות וסידורן מהגבוה לנמוך
forward_results_step8 <- do.call(rbind, forward_iteration_8)
forward_results_step8 <- forward_results_step8[order(forward_results_step8$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות
cat("--- Forward Selection: Iteration 8 ---\n")
cat("Baseline Model Complexity: 7 Predictors\n")
cat("Baseline Adj R^2:", round(baseline_adj_r2_forward_8, 5), "\n\n")
print(forward_results_step8)

# קיבלנו שהמשתנה המסביר אותו נרצה להכניס שמיני למודל הוא x_type_alcohol_interaction

#____________________ איטרציה תשיעית

# הגדרת המשתנים שכבר נבחרו (שמונה משתנים)
fixed_predictors <- c("x10_alcohol", "x3_volatile_acidity", "x8_density", 
                      "x2_fixed_acidity", "x1_type", "x_residual_sugar_pH_interaction",
                      "x6_chlorides", "x_type_alcohol_interaction")

# זיהוי המשתנים שנותרו לבדיקה
all_candidates <- setdiff(names(updated_5_df), c("y_quality", fixed_predictors))

# בניית מודל הבסיס (המנצח מהאיטרציה השמינית) ושמירת ה-Adjusted R^2 שלו
formula_base <- as.formula(paste("y_quality ~", paste(fixed_predictors, collapse = " + ")))
model_step_8 <- lm(formula_base, data = updated_5_df)
baseline_adj_r2_forward_9 <- summary(model_step_8)$adj.r.squared

# לולאה לבחינת הוספת המשתנה התשיעי
forward_iteration_9 <- lapply(all_candidates, function(var_to_add) {
  
  # הוספת המשתנה החדש למודל הקיים
  current_model <- update(model_step_8, as.formula(paste(". ~ . +", var_to_add)))
  
  # שליפת ה-Adjusted R^2
  adj_r2_val <- summary(current_model)$adj.r.squared
  
  data.frame(
    Variable_Added = var_to_add,
    New_Adjusted_R2 = adj_r2_val,
    Improvement = adj_r2_val - baseline_adj_r2_forward_9
  )
})

# איחוד התוצאות וסידורן מהגבוה לנמוך
forward_results_step9 <- do.call(rbind, forward_iteration_9)
forward_results_step9 <- forward_results_step9[order(forward_results_step9$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות
cat("--- Forward Selection: Iteration 9 ---\n")
cat("Baseline Model Complexity: 8 Predictors\n")
cat("Baseline Adj R^2:", round(baseline_adj_r2_forward_9, 5), "\n\n")
print(forward_results_step9)

# קיבלנו שהמשתנה המסביר אותו נרצה להכניס תשיעי למודל הוא x_is_dry

#____________________ איטרציה עשירית

# הוספת המשתנה החדש למודל הקיים
fixed_predictors <- c("x10_alcohol", "x3_volatile_acidity", "x8_density", 
                      "x2_fixed_acidity", "x1_type", "x_residual_sugar_pH_interaction",
                      "x6_chlorides", "x_type_alcohol_interaction", "x_is_dry")

# זיהוי המשתנים שנותרו לבדיקה בתוך updated_5_df
all_candidates <- setdiff(names(updated_5_df), c("y_quality", fixed_predictors))

# בניית מודל הבסיס (מודל עם 9 משתנים) ושמירת ה-Adjusted R^2 שלו
formula_base <- as.formula(paste("y_quality ~", paste(fixed_predictors, collapse = " + ")))
model_step_9 <- lm(formula_base, data = updated_5_df)
baseline_adj_r2_forward_10 <- summary(model_step_9)$adj.r.squared

# לולאה לבחינת הוספת המשתנה העשירי מתוך המועמדים שנותרו
forward_iteration_10 <- lapply(all_candidates, function(var_to_add) {
  
  # הוספת המשתנה החדש למודל הקיים
  current_model <- update(model_step_9, as.formula(paste(". ~ . +", var_to_add)))
  
  # שליפת ה-Adjusted R^2
  adj_r2_val <- summary(current_model)$adj.r.squared
  
  data.frame(
    Variable_Added = var_to_add,
    New_Adjusted_R2 = adj_r2_val,
    Improvement = adj_r2_val - baseline_adj_r2_forward_10
  )
})

# איחוד התוצאות לטבלה אחת וסידור מהגבוה לנמוך
forward_results_step10 <- do.call(rbind, forward_iteration_10)
forward_results_step10 <- forward_results_step10[order(forward_results_step10$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות
cat("--- Forward Selection: Iteration 10 (Corrected) ---\n")
cat("Baseline Model Complexity: 9 Predictors\n")
cat("Baseline Adj R^2:", round(baseline_adj_r2_forward_10, 5), "\n\n")
print(forward_results_step10)

# קיבלנו שהמשתנה המסביר אותו נרצה להכניס עשירי למודל הוא x_is_medium_dry

#____________________ איטרציה 11

# עדכון רשימת המשתנים שנבחרו (10 משתנים)
fixed_predictors <- c("x10_alcohol", "x3_volatile_acidity", "x8_density", 
                      "x2_fixed_acidity", "x1_type", "x_residual_sugar_pH_interaction",
                      "x6_chlorides", "x_type_alcohol_interaction", "x_is_dry", 
                      "x_is_medium_dry")

# זיהוי המועמדים שנותרו ב-updated_5_df
all_candidates <- setdiff(names(updated_5_df), c("y_quality", fixed_predictors))

# בניית מודל הבסיס (10 משתנים) ושמירת ה-Adjusted R^2 שלו
formula_base <- as.formula(paste("y_quality ~", paste(fixed_predictors, collapse = " + ")))
model_step_10 <- lm(formula_base, data = updated_5_df)
baseline_adj_r2_forward_11 <- summary(model_step_10)$adj.r.squared

# לולאת בדיקה להוספת המשתנה ה-11
forward_iteration_11 <- lapply(all_candidates, function(var_to_add) {
  
  # הוספת המשתנה למודל הקיים
  current_model <- update(model_step_10, as.formula(paste(". ~ . +", var_to_add)))
  
  # שליפת ה-Adjusted R^2
  adj_r2_val <- summary(current_model)$adj.r.squared
  
  data.frame(
    Variable_Added = var_to_add,
    New_Adjusted_R2 = adj_r2_val,
    Improvement = adj_r2_val - baseline_adj_r2_forward_11
  )
})

# איחוד וסידור התוצאות
forward_results_step11 <- do.call(rbind, forward_iteration_11)
forward_results_step11 <- forward_results_step11[order(forward_results_step11$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות
cat("--- Forward Selection: Iteration 11 ---\n")
cat("Baseline Model Complexity: 10 Predictors\n")
cat("Baseline Adj R^2:", round(baseline_adj_r2_forward_11, 5), "\n\n")
print(forward_results_step11)

# קיבלנו שהמשתנה המסביר אותו נרצה להכניס אחד-עשר למודל הוא x7_total_sulfur_dioxide

#____________________ איטרציה 12

# עדכון רשימת המשתנים שנבחרו (11 משתנים)
fixed_predictors <- c("x10_alcohol", "x3_volatile_acidity", "x8_density", 
                      "x2_fixed_acidity", "x1_type", "x_residual_sugar_pH_interaction",
                      "x6_chlorides", "x_type_alcohol_interaction", "x_is_dry", 
                      "x_is_medium_dry", "x7_total_sulfur_dioxide")

# זיהוי המועמדים שנותרו ב-updated_5_df
all_candidates <- setdiff(names(updated_5_df), c("y_quality", fixed_predictors))

# בניית מודל הבסיס (11 משתנים) ושמירת ה-Adjusted R^2 שלו
formula_base <- as.formula(paste("y_quality ~", paste(fixed_predictors, collapse = " + ")))
model_step_11 <- lm(formula_base, data = updated_5_df)
baseline_adj_r2_forward_12 <- summary(model_step_11)$adj.r.squared

# לולאת בדיקה להוספת המשתנה ה-12
forward_iteration_12 <- lapply(all_candidates, function(var_to_add) {
  
  # הוספת המשתנה למודל הקיים
  current_model <- update(model_step_11, as.formula(paste(". ~ . +", var_to_add)))
  
  # שליפת ה-Adjusted R^2
  adj_r2_val <- summary(current_model)$adj.r.squared
  
  data.frame(
    Variable_Added = var_to_add,
    New_Adjusted_R2 = adj_r2_val,
    Improvement = adj_r2_val - baseline_adj_r2_forward_12
  )
})

# איחוד וסידור התוצאות
forward_results_step12 <- do.call(rbind, forward_iteration_12)
forward_results_step12 <- forward_results_step11 <- forward_results_step12[order(forward_results_step12$New_Adjusted_R2, decreasing = TRUE), ]

# הצגת התוצאות
cat("--- Forward Selection: Iteration 12 ---\n")
cat("Baseline Model Complexity: 11 Predictors\n")
cat("Baseline Adj R^2:", round(baseline_adj_r2_forward_12, 5), "\n\n")
print(forward_results_step12)

# קיבלנו שהמשתנה המסביר x_citric_volatile_acid_interaction שנשאר אחרון בדאטה סט שלנו לא משפר את הקריטריון
# R^2 adj ולכן לא נוסיף אותו למודל

# _____________________ סיום רגרסיה לפנים וסיכום המודל הסופי _____________________ #

# model_step_11 הוא המודל הסופי ברגרסיה לפנים, נדפיס את הסיכום שלו:

#  חילוץ המדדים
model_step_11_summary <- summary(model_step_11)

# הצגת התוצאות
print(model_step_11_summary)

#_______________________________________________________________________________________________________

#_______ תרשים שגיאות מנורמלות מול תחזיות

# חילוץ התחזיות והשאריות המנורמלות מהמודל הנבחר
predictions <- fitted(model_step_3_backward)
std_residuals <- rstandard(model_step_3_backward)

# יצירת התרשים (Residuals vs Predicted y_quality Values)
plot(predictions, std_residuals,
     main = "Residuals vs Predicted y_quality Values",
     xlab = "Predicted Wine Quality (y_quality Values)",
     ylab = "Standardized Residuals",
     pch = 21, 
     bg = "steelblue", 
     col = "darkblue", 
     cex = 0.8,
     panel.first = grid())

# הוספת קו אופקי ב-0 (קו הייחוס)
abline(h = 0, col = "red", lwd = 2, lty = 2)

# הוספת קו החלקה לבחינת מגמות
lines(lowess(predictions, std_residuals), col = "darkorange", lwd = 2)

#_______ היסטוגרמה ו-QQתרשים

# הפקת השגיאות המנורמלות (Normalized Error)
stan_residuals <- rstandard(model_step_3_backward)

# יצירת תרשים QQ-Plot
qqnorm(stan_residuals, 
       main = "Normal Q-Q Plot of Normalized Errors",
       xlab = "Theoretical Quantiles",
       ylab = "Sample Standardized Residuals",
       pch = 21, bg = "steelblue", col = "darkblue")

# הוספת קו הייחוס (כמו abline(0,1) בדוגמה, אך מותאם סטטיסטית להתפלגות)
qqline(stan_residuals, col = "red", lwd = 2)

# יצירת היסטוגרמה
hist(stan_residuals, 
     breaks = 30, 
     col = "lightblue", 
     border = "white",
     xlab = "Normalized Error", 
     main = "Histogram of Normalized Error",
     probability = TRUE)

# הוספת עקומת נורמליות תיאורטית להשוואה
curve(dnorm(x, mean = mean(stan_residuals), sd = sd(stan_residuals)), 
      add = TRUE, col = "darkred", lwd = 2)


# הפקת השאריות הסטנדרטיות (Standardized Residuals)
stan_residuals <- rstandard(model_step_3_backward)

# יצירת תרשים Q-Q Plot
qqnorm(stan_residuals, 
       main = "Normal Q-Q Plot of Standardized Residuals",
       xlab = "Theoretical Quantiles", 
       ylab = "Sample Standardized Residuals",
       pch = 21, bg = "steelblue", col = "darkblue",
       panel.first = grid())

# הוספת קו ייחוס (הקו האידיאלי)
qqline(stan_residuals, col = "red", lwd = 2)

#_______________________________________________________________________________________________________

# __________ מבחן chow

# התקנה וטעינה של החבילה
if(!require(strucchange)) install.packages("strucchange")
library(strucchange)

# הגדרת נקודת הפיצול: חצי מהנתונים
split_point <- floor(nrow(updated_5_df) / 2)

# ביצוע מבחן Chow
# של המודל הסופי 
chow_result <- sctest(formula(model_step_3_backward), 
                      data = updated_5_df, 
                      type = "Chow", 
                      point = split_point)

# הצגת התוצאות
print(chow_result)

# __________ מבחן KS

# הפקת השאריות המנורמלות
stan_residuals <- rstandard(model_step_3_backward)

# מבחן Kolmogorov-Smirnov (KS-Test)
# אנחנו משווים את השאריות המנורמלות להתפלגות נורמלית סטנדרטית (mean=0, sd=1)
ks_results <- ks.test(stan_residuals, "pnorm", mean = 0, sd = 1)
print("--- Kolmogorov-Smirnov Test ---")
print(ks_results)

# __________ מבחן Shapiro-Wilk

# מבחן Shapiro-Wilk
# על 5000 אקראיות מתוך 5843 הרשומות שלנו
stan_residuals <- rstandard(model_step_3_backward)

# דגימה אקראית של 5000 ערכים וביצוע המבחן
set.seed(123) # לשמירה על תוצאות עקביות בכל הרצה
shapiro_sample <- shapiro.test(sample(stan_residuals, 5000))

print("--- Shapiro-Wilk Test (on 5,000 sampled residuals) ---")
print(shapiro_sample)

#_______________________________________________________________________________________________________

#__________x2_fixed_acidity transformations

# חישוב המתאם עבור המשתנה חומצה קבועה המקורי
cor_original <- cor(updated_df$x2_fixed_acidity, updated_df$y_quality, use = "complete.obs")

# חישוב המתאם עבור המשתנה בריבוע (x^2)
cor_squared <- cor(updated_df$x2_fixed_acidity^2, updated_df$y_quality, use = "complete.obs")

# חישוב המתאם עבור שורש המשתנה (sqrt)
cor_sqrt <- cor(sqrt(updated_df$x2_fixed_acidity), updated_df$y_quality, use = "complete.obs")

# ריכוז התוצאות בטבלה נוחה להשוואה
results <- data.frame(
  Transformation = c("Original", "Squared (^2)", "Square Root (sqrt)"),
  Correlation = c(cor_original, cor_squared, cor_sqrt)
)

print(results)

# מצאנו ששורש חומציות קבועה בעל מתאם גבוה יותר מהשאר

#__________x4_citric_acid transformations

# חישוב המתאם עבור חומצת לימון במצבה המקורי
cor_citric_orig <- cor(updated_df$x4_citric_acid, updated_df$y_quality, use = "complete.obs")

# חישוב המתאם עבור חומצת לימון בריבוע (x^2)
cor_citric_sq <- cor(updated_df$x4_citric_acid^2, updated_df$y_quality, use = "complete.obs")

# חישוב המתאם עבור שורש חומצת הלימון (sqrt)
cor_citric_sqrt <- cor(sqrt(updated_df$x4_citric_acid), updated_df$y_quality, use = "complete.obs")

# ריכוז התוצאות להשוואה
citric_results <- data.frame(
  Transformation = c("Original Citric Acid", "Squared Citric (^2)", "Square Root Citric (sqrt)"),
  Correlation = c(cor_citric_orig, cor_citric_sq, cor_citric_sqrt)
)

print(citric_results)

# מצאנו ששורש ה-ph בעל מתאם גבוה יותר מהשאר

#_______________________________________________________________________________________________________

#___________ הוספה של שורש חומצה קבועה

# חילוץ ה-Adjusted R2 של המודל הנוכחי (לפני השינוי)
adj_r2_old <- summary(model_step_3_backward)$adj.r.squared

# יצירת מודל חדש הכולל את שורש x2_fixed_acidity
# אנחנו משתמשים ב-update כדי לשמור על כל המשתנים הקיימים ולהוסיף את החדש
model_with_sqrt <- update(model_step_3_backward, . ~ . + sqrt(x2_fixed_acidity))

# חילוץ ה-Adjusted R2 של המודל החדש
adj_r2_new <- summary(model_with_sqrt)$adj.r.squared

# הצגת השוואה בטבלה
r2_comparison <- data.frame(
  Model = c("model_step_3_backward", "Model + sqrt(x2_fixed_acidity)"),
  Adjusted_R2 = c(adj_r2_old, adj_r2_new),
  Difference = c(0, adj_r2_new - adj_r2_old)
)

print(r2_comparison)

#___________ הוספה של שורש חומצה קבועה ושורש חומצה ציטרית

#____ יצירה של updated_6_df שמכיל את המשתנה 

# יצירת updated_6_df והעתקת הנתונים מ-updated_5_df
updated_6_df <- updated_5_df

# שליפת העמודה בצורה בטוחה
citric_val <- updated_df[rownames(updated_5_df), "x4_citric_acid"]
updated_6_df$x4_citric_acid <- as.numeric(unlist(citric_val))

# בנייה מחדש של המודל על בסיס הנתונים החדשים
# אנחנו מוודאים שהמודל הקודם והחדש "מכירים" את updated_6_df
model_with_sqrt <- update(model_with_sqrt, data = updated_6_df)

model_with_two_sqrts <- update(model_with_sqrt, 
                               . ~ . + sqrt(x4_citric_acid), 
                               data = updated_6_df)

# חישוב והצגת ה-Adjusted R2
adj_r2_prev <- summary(model_with_sqrt)$adj.r.squared
adj_r2_final <- summary(model_with_two_sqrts)$adj.r.squared

cat("Adjusted R2 (With sqrt Citric Acid and sqrt Fixed Acidity):", adj_r2_final, "\n")
cat("Improvement:", adj_r2_final - adj_r2_prev, "\n")

#___________ הוספה של שורש חומצה ציטרית בלבד

# הסרת המשתנה sqrt(x2_fixed_acidity) מהמודל האחרון
model_only_citric_sqrt <- update(model_with_two_sqrts, 
                                 . ~ . - sqrt(x2_fixed_acidity))

r2_both <- summary(model_with_two_sqrts)$adj.r.squared
r2_only_citric <- summary(model_only_citric_sqrt)$adj.r.squared

# בניית הטבלה בצורה תקינה
r2_comparison_final <- data.frame(
  Model_Description = c("With both sqrts", "Only sqrt x4_citric_acid"),
  Adjusted_R2 = c(r2_both, r2_only_citric)
)

# הדפסה
print(r2_comparison_final)

#_______________________________________________________________________________________________________

#_____box_cox

# טעינת חבילת MASS
if(!require(MASS)) install.packages("MASS")
library(MASS)

# הרצת מבחן Box-Cox ושמירת התוצאות לאובייקט bc
bc <- boxcox(model_step_3_backward, plotit = TRUE)

# מציאת הלמדא האופטימלית (הערך המקסימלי)
lambda_optimal <- bc$x[which.max(bc$y)]

# חישוב טווח הביטחון (95%)
# אנחנו מחפשים את הערכים שמעל הקו המקווקו בגרף
limit <- max(bc$y) - 0.5 * qchisq(0.95, 1)
conf_interval <- bc$x[bc$y > limit]
lambda_low <- min(conf_interval)
lambda_high <- max(conf_interval)

# הדפסת התוצאות למסך
cat("--- Box-Cox Transformation Results ---", "\n")
cat("Optimal Lambda (Max):", round(lambda_optimal, 4), "\n")
cat("95% Confidence Interval: [", round(lambda_low, 4), ",", round(lambda_high, 4), "]\n")
cat("---------------------------------------", "\n")

# קיבלנו שהלמדא המקסימלית היא 0.7071 ולכן נבנה מודל רגרסיה חדש שבו המשתנה המוסבר הוא y^0.7071
# במודל החדש נכתוב רק y^0.7071
# כי ברגרסיה ליניארית, החסרה של קבוע (פחות 1) וחילוק בקבוע הם טרנספורמציות ליניאריות.
# החסרת 1 רק מזיזה את ה-Intercept (חותך).
# החילוק בלמדא רק משנה את קנה המידה של המקדמים
# הם לא משנים את R^2adj
# לכן, כדי לשמור על מודל פשוט וקריא, נבחר להשתמש רק בחזקה עצמה.

#_______________________________________________________________________________________________________

# בניית מודל רגרסיה חדש 

# בניית המודל החדש עם הטרנספורמציה האופטימלית
model_transformed <- update(model_step_3_backward, I(y_quality^0.7071) ~ .)

# סיכום המודל החדש
summary(model_transformed)

# השוואת ה-Adjusted R2 (זהירות: קנה המידה השתנה)
r2_old <- summary(model_step_3_backward)$adj.r.squared
r2_new <- summary(model_transformed)$adj.r.squared

cat("Original Adjusted R2:", r2_old, "\n")
cat("Transformed Adjusted R2:", r2_new, "\n")

# השוואה ויזואלית של השאריות
par(mfrow=c(1,2)) # הצגת שני גרפים זה לצד זה
plot(model_step_3_backward, which=2, main="Original Model (QQ)")
plot(model_transformed, which=2, main="Transformed Model (QQ)")

#_______________________________________________________________________________________________________

# חילוץ המדדים
model_summary_final <- summary(model_step_3_backward)

# יצירת טבלה מרכזת למדדים
model_metrics_final <- data.frame(
  Metric = c("Adjusted R-squared", "AIC", "BIC"),
  Value = c(model_summary_final$adj.r.squared, AIC(model_step_3_backward), BIC(model_step_3_backward))
)

# הצגת התוצאות
print(model_metrics_final)

#_______________________________________________________________________________________________________

# תודה רבה!