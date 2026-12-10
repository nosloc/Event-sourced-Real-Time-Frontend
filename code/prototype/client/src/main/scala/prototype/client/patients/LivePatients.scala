package prototype.client.patients

import prototype.api.Patient
import prototype.client.Api
import prototype.client.live.{LiveData, LiveFeed, ReplayedLiveData, Same}
import prototype.shared.livedata.LiveDefinition
import prototype.shared.patient.PatientEvent

object LivePatients:
  // Its name in the trace
  val name: String = "patients"

  // The live data it asks the stream for
  val liveDef: LiveDefinition = LiveDefinition.Patients

  def apply(
      feed: LiveFeed
  ): LiveData[List[Patient]] =
    ReplayedLiveData.keyless[List[Patient], PatientEvent](
      feed = feed,
      name = name,
      load = Api.patients
        .listPatients()
        .map(response => (response.patients, response.catchUp)),
      decode = PatientEventDecoder.decode,
      evolve = PatientListEvolve.evolve,
      same = Same.byId(_.id)
    )
