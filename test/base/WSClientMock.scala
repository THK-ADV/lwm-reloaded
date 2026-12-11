package base

import scala.concurrent.Future

import org.mockito.ArgumentMatchers.any
import org.mockito.ArgumentMatchers.anyString
import org.mockito.Mockito.when
import org.scalatestplus.mockito.MockitoSugar
import play.api.libs.ws.WSClient
import play.api.libs.ws.WSRequest
import play.api.libs.ws.WSResponse

trait WSClientMock extends MockitoSugar {

  val wsClient   = mock[WSClient]
  val wsRequest  = mock[WSRequest]
  val wSResponse = mock[WSResponse]

  when(wsClient.url(anyString())).thenReturn(wsRequest)

  when(wsRequest.withHttpHeaders(any())).thenReturn(wsRequest)
  when(wsRequest.withAuth(any(), any(), any())).thenReturn(wsRequest)
  when(wsRequest.withBody(any())(using any())).thenReturn(wsRequest)
  when(wsRequest.withQueryStringParameters(any())).thenReturn(wsRequest)
  when(wsRequest.withMethod(any())).thenReturn(wsRequest)

  when(wsRequest.get()).thenReturn(Future.successful(wSResponse))
  when(wsRequest.post(anyString())(using any()))
    .thenReturn(Future.successful(wSResponse))
}
