import { Hono } from 'hono'

const app = new Hono()

app.get('/plaintext', (c) => c.text('Hello, World!'))
app.get('/json', (c) => c.json({ message: 'Hello, World!', id: 42, ok: true }))
app.get('/users/:id', (c) => {
  const id = c.req.param('id')
  return c.json({
    id: Number.parseInt(id, 10) || 0,
    name: `user-${id}`,
    ok: true,
  })
})

const port = Number(process.env.PORT ?? 8080)

export default {
  port,
  hostname: '127.0.0.1',
  fetch: app.fetch,
}
