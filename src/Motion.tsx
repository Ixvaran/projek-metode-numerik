import { useLayoutEffect, useRef } from "react";

const ease = "cubic-bezier(.23, 1, .32, 1)";

// Keep the hit area stationary. Only the inner face moves toward the pointer.
function tactile(element:HTMLElement, signal:AbortSignal) {
  const face = element.querySelector<HTMLElement>(".face")!;
  const shine = face.querySelector<HTMLElement>(".reflection")!;
  const card = element.matches(".modules a");
  let frame=0, last=0, x=0, y=0, vx=0, vy=0, tx=0, ty=0;
  function update(now:number) {
    const dt = Math.min((now-last)/1000, 1/30);
    last=now;
    // Damped spring integrated in small steps for slow frames.
    for(let time=dt; time>0; time-=1/120){
      const h=Math.min(time,1/120);
      vx+=(100*(tx-x)-13*vx)*h;
      vy+=(100*(ty-y)-13*vy)*h;
      x+=vx*h; y+=vy*h;
    }
    face.style.transform=card
       ? 'perspective(1000px) rotateX('+(-y*4)+'deg) rotateY('+x*5+'deg)'
       : 'translate3d('+x*6+'px,'+y*4+'px,0)';
    shine.style.transform='translate3d('+x*30+'%,'+y*32+'%,0)';
    frame=0;
    if(Math.abs(tx-x)+Math.abs(ty-y)+Math.abs(vx)+Math.abs(vy)>.005)frame=requestAnimationFrame(update);
    else if(!tx&&!ty)face.style.removeProperty("transform");
  }
  const wake=()=>{if(!frame){last=performance.now();frame=requestAnimationFrame(update)}};
  let rect:DOMRect|undefined;
  element.addEventListener("pointerenter",()=>{rect=element.getBoundingClientRect()},{signal});
  element.addEventListener("pointermove",e=>{
    if(e.pointerType==="touch")return;
    rect??=element.getBoundingClientRect();
    tx=2*(e.clientX-rect.left)/rect.width-1;
    ty=2*(e.clientY-rect.top)/rect.height-1;
    wake()
  },{signal});
  const reset=()=>{tx=ty=0;rect=undefined;wake()};
  element.addEventListener("pointerleave",reset,{signal});
  element.addEventListener("pointercancel",reset,{signal});
  signal.addEventListener("abort",()=>{cancelAnimationFrame(frame);face.style.removeProperty("transform");shine.style.removeProperty("transform")});
}

export function Motion({page}:{page:number}){
  const sky=useRef<HTMLDivElement>(null)
  const bar=useRef<HTMLDivElement>(null)
  useLayoutEffect(()=>{
    const main=document.querySelector("main")!
    const header=document.querySelector("header")!
    const ambient=sky.current!
    const layer=ambient.querySelector<HTMLElement>(".lights")!
    const spot=ambient.querySelector<HTMLElement>(".spotlight")!
    const scene=main.querySelector<HTMLElement>(".parallax")
    const reduce=matchMedia("(prefers-reduced-motion: reduce)")
    const mouse=matchMedia("(hover: hover) and (pointer: fine)")
    const progress=bar.current!
    let controller:AbortController
    function start(){
      controller?.abort()
      controller=new AbortController()
      const {signal}=controller
      const moving=!reduce.matches;
      let frame=0,prev=window.scrollY,velocity=0,max=1,vh=1
      const render=()=>{
        frame=0
        const scroll=Math.max(0,window.scrollY)
        const amount=Math.min(1,scroll/max)
        velocity=velocity*.8+Math.min(100,Math.abs(scroll-prev))*.2
        prev=scroll
        header.classList.toggle('scrolled',scroll>10)
        progress.style.transform='scaleX('+amount+')'
        if(!moving)return
        layer.style.transform='translate3d('+(-amount*24)+'%, '+(-amount*18)+'%,0) scale('+(1+velocity*.001)+')'
        if(scene && scroll<vh*1.6){
          const ratio=Math.min(1,scroll/vh)
          scene.style.transform='translate3d(0,'+(ratio*52)+'px,0) scale('+(1-ratio*.09)+')'
        }
        if(velocity>.15)schedule()
      }
      function schedule(){if(!frame)frame=requestAnimationFrame(render)}
      const resize=()=>{
        vh=window.innerHeight
        max=Math.max(1,document.documentElement.scrollHeight-vh)
        schedule()
      }
      const sizeObserver=new ResizeObserver(resize)
      sizeObserver.observe(document.body)
      window.addEventListener("scroll",schedule,{passive:true,signal})
      window.addEventListener("resize",resize,{passive:true,signal})
      resize()
      signal.addEventListener("abort",()=>{
        sizeObserver.disconnect()
        cancelAnimationFrame(frame)
        scene?.style.removeProperty("transform")
        layer.style.removeProperty("transform")
        spot.style.opacity="0"
      })
      if(!moving)return
      if(mouse.matches){
        main.querySelectorAll<HTMLElement>(".modules a,.hero .actions a").forEach(el=>tactile(el,signal))
        let pointerFrame=0,x=0,y=0
        window.addEventListener("pointermove",e=>{
          if(e.pointerType==='touch')return
          x=e.clientX;y=e.clientY
          if(!pointerFrame)pointerFrame=requestAnimationFrame(()=>{
            spot.style.transform='translate3d('+x+'px,'+y+'px,0)'
            spot.style.opacity="1";pointerFrame=0
          })
        },{signal,passive:true})
        document.documentElement.addEventListener("pointerleave",()=>{spot.style.opacity="0"},{signal})
        signal.addEventListener("abort",()=>cancelAnimationFrame(pointerFrame))
      }
      const animations:Animation[]=[]
      const observe=new IntersectionObserver(entries=>{
        for(const entry of entries){
          if(!entry.isIntersecting) continue
          const el=entry.target as HTMLElement
          const index=Number(el.dataset.order||0)
          animations.push(el.animate([{opacity:.12,transform:'translateY(22px) scale(.98)'},{opacity:1,transform:'none'}],{duration:600,delay:index*65,fill:'backwards',easing:ease}))
          observe.unobserve(el)
        }
      },{rootMargin:"0px 0px 30px 0px"})
      main.querySelectorAll(".modules a,.journey-end").forEach(el=>observe.observe(el))
      signal.addEventListener("abort",()=>{observe.disconnect();animations.forEach(a=>a.cancel())})
    }
    start()
    reduce.addEventListener('change',start)
    mouse.addEventListener('change',start)
    return()=>{controller.abort();reduce.removeEventListener('change',start);mouse.removeEventListener('change',start)}
  },[page])
  return <>
   <div ref={sky} className={'atmosphere '+(page?'quiet':'')} aria-hidden="true">
    <div className="lights"><i/><i/></div><div className="spotlight"/>
   </div>
   <div className="reading-progress" ref={bar} aria-hidden="true"/>
  </>
}
