setwd("D://Komputasi Statistika//DistCont")

usethis::use_git()


system("git --version")
system("git status")

system("git config --list", intern = TRUE)
system('git config user.name "Abdullahkafabih"')
system('git config user.email "23611114@students.uii.ac.id"')


system("git remote add origin https://github.com/Abdullahkafabih/DistContPR.git")
system("git remote set-url origin https://github.com/Abdullahkafabih/DistContPR.git")
system("git branch -M main")
system("git push -u origin main")

#Verifikasi koneksi
system("git log --oneline")
system("git branch")

