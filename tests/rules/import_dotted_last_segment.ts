import { Chart } from 'chart.js'
import { Server } from 'socket.io'
import { f } from './user.model'
import { Chart as OtherChart } from 'other.js'

// ruleid: dotted-last-segment-chart
new Chart()
// ruleid: dotted-last-segment-socket
Server()
// ruleid: dotted-last-segment-model
f()
// ok: dotted-last-segment-chart
new OtherChart()
