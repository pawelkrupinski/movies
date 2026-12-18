package pl.kinowo.ui

import androidx.lifecycle.ViewModel
import androidx.lifecycle.ViewModelProvider
import java.time.Clock
import kotlinx.coroutines.CoroutineScope
import kotlinx.coroutines.Dispatchers
import kotlinx.coroutines.SupervisorJob
import pl.kinowo.auth.AuthRepository
import pl.kinowo.auth.HiddenFilmsClient
import pl.kinowo.auth.LanguageClient
import pl.kinowo.auth.StateSyncService
import pl.kinowo.data.CatalogRepository
import pl.kinowo.data.ClientSupportGate
import pl.kinowo.data.DetailsRepository
import pl.kinowo.data.RepertoireRepository
import pl.kinowo.data.UserPreferences
import pl.kinowo.location.GrantedLocationSource
import pl.kinowo.net.CinemaCatalogApi

/** Builds the [KinowoViewModel] with the one scope it shares with its [StateSyncService]. */
class KinowoViewModelFactory(
    private val repository: RepertoireRepository,
    private val detailsRepository: DetailsRepository,
    private val prefs: UserPreferences,
    internal val authRepository: AuthRepository,
    internal val hiddenFilmsClient: HiddenFilmsClient,
    internal val languageClient: LanguageClient,
    private val catalogApi: CinemaCatalogApi,
    private val catalogRepository: CatalogRepository,
    private val location: GrantedLocationSource,
    private val clientSupportGate: ClientSupportGate,
    private val clock: Clock,
) : ViewModelProvider.Factory {
    @Suppress("UNCHECKED_CAST")
    override fun <T : ViewModel> create(modelClass: Class<T>): T {
        // What the default `viewModelScope` would be; built here so the sync
        // service shares it and is cancelled with the ViewModel.
        val scope = CoroutineScope(SupervisorJob() + Dispatchers.Main.immediate)
        val sync = StateSyncService(prefs, authRepository.user, hiddenFilmsClient, languageClient, scope)
        return KinowoViewModel(
            repository, detailsRepository, prefs, authRepository, sync,
            catalogApi, catalogRepository, location, clientSupportGate, clock, scope,
        ) as T
    }
}
