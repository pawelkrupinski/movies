package pl.kinowo.model

/** The cities the picker tests arrange: a US state tree, Poland, and the UK's England / West Midlands tree. */
object CityFixtures {
    val losAngeles = City("los-angeles", "Los Angeles", 34.05, -118.24, "us", "California")
    val sanDiego = City("san-diego", "San Diego", 32.72, -117.16, "us", "California")
    val austin = City("austin", "Austin", 30.27, -97.74, "us", "Texas")
    val poznan = City("poznan", "Poznań", 52.41, 16.93, "pl")

    val birmingham = City("birmingham", "Birmingham", 52.46, -1.9, "uk", "England", "West Midlands")
    val dudley = City("dudley", "Dudley", 52.5, -2.09, "uk", "England", "West Midlands")
    val cheshire = City("cheshire", "Cheshire", 53.29, -2.5, "uk", "England")
}
